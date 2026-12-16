(defpackage #:posthog-tests
  (:use #:cl)
  (:import-from #:mentat-http #:jget #:obj #:parse-json))

(in-package #:posthog-tests)

(defmacro with-api ((handler) &body body)
  `(let ((original (symbol-function 'posthog::api)))
     (unwind-protect
          (progn (setf (symbol-function 'posthog::api) ,handler) ,@body)
       (setf (symbol-function 'posthog::api) original))))

(defun errors-p (thunk)
  (handler-case (progn (funcall thunk) nil) (error () t)))

(defun run ()
  (let* ((inputs (obj "text" (obj "value" posthog::*old-user-line*)
                      "blocks" (obj "value" (vector (obj "type" "context"
                                                         "elements" (vector (obj "text" posthog::*old-user-line*)))))))
         (object (obj "id" "test" "updated_at" "one" "inputs" inputs))
         (writes 0))
    (with-api ((lambda (method region path &key json query)
                 (declare (ignore query))
                 (assert (eq region :us))
                 (assert (equal path "projects/42/hog_functions/test/"))
                 (ecase method
                   (:get object)
                   (:patch
                    (incf writes)
                    (assert (equal posthog::*user-fallback-line* (jget json "inputs" "text" "value")))
                    (assert (equal posthog::*user-fallback-line*
                                   (jget json "inputs" "blocks" "value" 0 "elements" 0 "text")))
                    object))))
      (let ((plan (posthog:plan-hog-function-user-fallback "test" :project-id 42)))
        (assert (= 2 (length (jget plan "changes"))))
        (assert (equal posthog::*old-user-line* (jget inputs "text" "value")))
        (assert (errors-p (lambda () (posthog:apply-hog-function-user-fallback plan))))
        (setf (gethash "updated_at" object) "two")
        (assert (errors-p (lambda () (posthog:apply-hog-function-user-fallback plan :approved t))))
        (assert (zerop writes))
        (assert (eq t (jget (posthog:apply-hog-function-user-fallback
                             (posthog:plan-hog-function-user-fallback "test" :project-id 42) :approved t)
                            "applied")))
        (assert (= 1 writes)))))
  ;; Preserving false/empty/null and comparing the expected live filters is essential.
  (let ((expected (parse-json "{\"groups\":[],\"payloads\":{},\"enabled\":false,\"value\":null}"))
        (live (parse-json "{\"enabled\":false,\"payloads\":{},\"value\":null,\"groups\":[]}"))
        (updated (obj "groups" (vector (obj "rollout_percentage" 10)))) (writes 0))
    (with-api ((lambda (method _region _path &key json)
                 (declare (ignore _region _path))
                 (ecase method
                   (:get (obj "filters" live))
                   (:patch (incf writes) (assert (eq updated (jget json "filters"))) json))))
      (assert (errors-p (lambda () (posthog:update-feature-flag-filters 1 (obj) updated
                                                                          :project-id 42 :approved t))))
      (assert (zerop writes))
      (posthog:update-feature-flag-filters 1 expected updated :project-id 42 :approved t)
      (assert (= 1 writes))))
  (let ((calls 0))
    (with-api ((lambda (_method _region _path &key query)
                 (declare (ignore _method _region _path))
                 (let ((offset (cdr (assoc "offset" query :test #'equal))))
                   (assert (= offset calls))
                   (incf calls)
                   (obj "results" (vector (obj "id" (format nil "r~D" offset) "distinct_id" "private"
                                               "person" (obj "properties" (obj "handle" (if (zerop offset) "no" "yes")))))
                        "count" 4 "next" "never follow a supplied URL"))))
      (let ((result (posthog:find-recordings-by-person-property "handle" "yes"
                                                                :max-recordings 2 :page-size 1)))
        (assert (equal "recording-limit" (jget result "stopped_because")))
        (assert (equal "r1" (jget result "matches" 0 "id")))
        (assert (not (jget result "matches" 0 "distinct_id")))
        (assert (= 2 calls)))))
  (assert (errors-p (lambda () (posthog:recording "id/../settings"))))
  ;; A failed alert must report the insight it already created, so nobody retries blindly.
  (let (paths)
    (with-api ((lambda (method _region path &key json)
                 (declare (ignore _region))
                 (assert (eq method :post))
                 (push path paths)
                 (if (search "insights" path)
                     (obj "id" 7)
                     (progn (assert (= 7 (jget json "insight"))) (error "boom")))))
      (assert (errors-p (lambda () (posthog:create-insight-alert (obj) (obj) :project-id 42))))
      (assert (null paths))
      (let ((message (handler-case (posthog:create-insight-alert (obj) (obj) :project-id 42 :approved t)
                       (error (condition) (princ-to-string condition)))))
        (assert (search "\"insight\":7" message))
        (assert (equal '("environments/42/alerts/" "environments/42/insights/") paths)))))
  ;; One input changes; every other field survives, and a stale EXPECTED or drift refuses.
  (let* ((live (parse-json "{\"id\":\"f\",\"updated_at\":\"one\",\"version\":1,\"bytecode\":[1],
\"inputs\":{\"channel\":{\"value\":\"C1\",\"bytecode\":[2]},
\"blocks\":{\"value\":[{\"text\":\"old\",\"type\":\"section\"}],\"bytecode\":[3]}}}"))
         (writes 0) drift)
    (with-api ((lambda (method _region path &key json)
                 (declare (ignore _region))
                 (assert (equal path "projects/42/hog_functions/f/"))
                 (ecase method
                   (:get live)
                   (:patch
                    (incf writes)
                    (assert (equal "one" (jget json "base_updated_at")))
                    (assert (equal "C1" (jget json "inputs" "channel" "value")))
                    (assert (equal "section" (jget json "inputs" "blocks" "value" 0 "type")))
                    (setf live (posthog::copy-json live)
                          (gethash "inputs" live) (posthog::copy-json (jget json "inputs"))
                          (gethash "updated_at" live) "two"
                          (gethash "version" live) 2
                          (gethash "bytecode" (jget live "inputs" "blocks")) #(4))
                    (when drift (setf (gethash "value" (jget live "inputs" "channel")) "C2"))
                    live))))
      (flet ((update (expected &rest options)
               (apply #'posthog:update-hog-function-input "f" "blocks" expected "new"
                      :path '(0 "text") :project-id 42 options)))
        (assert (errors-p (lambda () (update "old"))))
        (assert (errors-p (lambda () (update "stale" :approved t))))
        (assert (zerop writes))
        (assert (equal "two" (jget (update "old" :approved t) "updated_at")))
        (assert (equal "new" (jget live "inputs" "blocks" "value" 0 "text")))
        (setf drift t)
        (assert (errors-p (lambda () (posthog:update-hog-function-input
                                      "f" "blocks" (jget live "inputs" "blocks" "value") #()
                                      :project-id 42 :approved t))))
        (assert (= 2 writes)))))
  (format t "PostHog skill tests passed.~%"))
