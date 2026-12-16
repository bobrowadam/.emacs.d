;;;; tests.lisp --- Offline tests for the Elasticsearch skill's rule writers

(defpackage #:elasticsearch-tests
  (:use #:cl)
  (:import-from #:mentat-http #:jget #:parse-json #:to-json)
  (:export #:run-tests))

(in-package #:elasticsearch-tests)

(defmacro with-replaced (bindings &body body)
  (if bindings
      (destructuring-bind (name function) (first bindings)
        (let ((old (gensym)))
          `(let ((,old (symbol-function ',name)))
             (unwind-protect
                  (progn (setf (symbol-function ',name) ,function)
                         (with-replaced ,(rest bindings) ,@body))
               (setf (symbol-function ',name) ,old)))))
      `(progn ,@body)))

(defun expect-error (message thunk)
  (let ((condition (handler-case (progn (funcall thunk) nil)
                     (error (condition) condition))))
    (assert (and condition (search message (princ-to-string condition)))
            (condition) "Expected an error containing ~S, got ~S." message condition)))

(defparameter *id* "6f9ee2aa-bb96-47b5-ae2c-cd8f2ba0fa66")

(defun sample-rule ()
  (parse-json (format nil "{\"id\":~S,\"name\":\"Errors\",\"enabled\":true,\"rule_type_id\":\".es-query\",
\"params\":{\"esqlQuery\":{\"esql\":\"FROM logs | WHERE a\"},\"threshold\":[2]},
\"actions\":[{\"id\":\"slack\",\"group\":\"query matched\",\"params\":{\"message\":\"old\"}},
             {\"id\":\"slack\",\"group\":\"recovered\",\"params\":{\"message\":\"ok\"}}]}" *id*)))

(defun fake-kibana ()
  "Return a fake KIBANA over one stored rule and the list of writes it saw."
  (let ((stored (sample-rule)) (writes '()))
    (values
     (lambda (method path &key json &allow-other-keys)
       (ecase method
         (:get (parse-json (to-json stored)))
         (:put (push (list :put path) writes)
          (setf stored (parse-json (to-json json))))
         (:post (push (list :post path) writes)
          (cond ((search "_disable" path) (setf (gethash "enabled" stored) nil))
                ((search "_enable" path) (setf (gethash "enabled" stored) t)))
          (mentat-http:obj))))
     (lambda () (reverse writes)))))

(defmacro with-fake-kibana ((writes) &body body)
  (let ((fake (gensym)))
    `(multiple-value-bind (,fake ,writes) (fake-kibana)
       (declare (ignorable ,writes))
       (with-replaced ((elasticsearch::kibana ,fake))
         ,@body))))

(defun test-update-rule ()
  ;; Each place changes only while the live value equals EXPECTED, and a
  ;; repeat call after success only verifies.
  (with-fake-kibana (writes)
    (assert (equal "FROM logs | WHERE b"
                   (es:update-rule *id* "Errors" :query "FROM logs | WHERE a" "FROM logs | WHERE b")))
    (assert (equal "FROM logs | WHERE b"
                   (es:update-rule *id* "Errors" :query "FROM logs | WHERE a" "FROM logs | WHERE b")))
    (assert (= 1 (length (funcall writes))))
    (expect-error "query changed"
                  (lambda () (es:update-rule *id* "Errors" :query "FROM logs | WHERE a" "FROM x"))))
  (with-fake-kibana (writes)
    (let ((live (es:update-rule *id* "Errors" :params '(("threshold" . #(2))) '(("threshold" . #(5))))))
      (assert (equalp #(5) (cdr (assoc "threshold" live :test #'string=)))))
    (expect-error "threshold changed"
                  (lambda () (es:update-rule *id* "Errors" :params '(("threshold" . #(2)))
                                             '(("threshold" . #(9)))))))
  (with-fake-kibana (writes)
    (assert (= 1 (es:update-rule *id* "Errors" :message "old" "new")))
    (assert (= 1 (es:update-rule *id* "Errors" :message "old" "new")))
    (expect-error "expected message"
                  (lambda () (es:update-rule *id* "Errors" :message "missing" "other"))))
  ;; A renamed rule or an unknown place changes nothing.
  (with-fake-kibana (writes)
    (expect-error "refusing to change"
                  (lambda () (es:update-rule *id* "Other" :query "FROM logs | WHERE a" "x")))
    (expect-error "" (lambda () (es:update-rule *id* "Errors" :actions "a" "b")))
    (assert (null (funcall writes)))))

(defun test-set-rule-enabled ()
  (with-fake-kibana (writes)
    (assert (null (es:set-rule-enabled *id* "Errors" nil)))
    (assert (eq t (es:set-rule-enabled *id* "Errors" :yes)))
    (assert (equal '("_disable" "_enable")
                   (mapcar (lambda (w) (subseq (second w) (1+ (position #\/ (second w) :from-end t))))
                           (funcall writes))))
    (expect-error "refusing to change" (lambda () (es:set-rule-enabled *id* "Other" t)))))

(defun test-snooze-rule ()
  (expect-error "UTC time" (lambda () (elasticsearch::parse-until "tomorrow")))
  (assert (= (encode-universal-time 0 0 3 3 12 2026 0)
             (elasticsearch::parse-until "2026-12-03T03:00:00Z")))
  (with-fake-kibana (writes)
    (expect-error "not in the future"
                  (lambda () (es:snooze-rule *id* "Errors" "2000-01-01T00:00:00Z")))
    (assert (null (funcall writes))))
  ;; UNTIL NIL deletes every schedule and verifies the rule is unsnoozed.
  (let ((schedules (list (mentat-http:obj "id" "s1") (mentat-http:obj "id" "s2")))
        (deleted '()))
    (with-replaced
        ((elasticsearch::kibana
          (lambda (method path &key &allow-other-keys)
            (ecase method
              (:get (sample-rule))
              (:delete (push (subseq path (1+ (position #\/ path :from-end t))) deleted)
               (setf schedules (rest schedules))))))
         (elasticsearch::internal-rule
          (lambda (id)
            (declare (ignore id))
            (mentat-http:obj "snooze_schedule" (coerce schedules 'vector)
                             "is_snoozed_until" (if schedules "2026-12-03T03:00:00.000Z" 'null)))))
      (assert (null (es:snooze-rule *id* "Errors" nil)))
      (assert (equal '("s1" "s2") (reverse deleted))))))

(defun run-tests ()
  (test-update-rule)
  (test-set-rule-enabled)
  (test-snooze-rule)
  (format t "Elasticsearch skill tests passed.~%"))
