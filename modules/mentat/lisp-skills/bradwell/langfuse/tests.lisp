;;;; tests.lisp --- Offline tests for the Langfuse skill

(defpackage #:langfuse-tests
  (:use #:cl)
  (:import-from #:mentat-http #:jget #:obj #:parse-json)
  (:export #:run-tests))

(in-package #:langfuse-tests)

(defun expect-error (message thunk)
  (let ((condition (handler-case (progn (funcall thunk) nil)
                     (error (condition) condition))))
    (assert (and condition (search message (princ-to-string condition)))
            (condition) "Expected an error containing ~S, got ~S." message condition)))

(defmacro with-fake-get ((function) &body body)
  "Run BODY with LANGFUSE::GET-JSON replaced by FUNCTION, so no credentials
or requests are used."
  (let ((old (gensym)))
    `(let ((,old (symbol-function 'langfuse::get-json)))
       (unwind-protect (progn (setf (symbol-function 'langfuse::get-json) ,function) ,@body)
         (setf (symbol-function 'langfuse::get-json) ,old)))))

(defparameter *from* "2026-11-27T07:37:00Z")
(defparameter *to* "2026-11-27T07:47:00Z")

(defun test-validation ()
  ;; Bad input fails before any credential lookup or request.
  (with-fake-get ((lambda (&rest args) (error "Unexpected request ~S." args)))
    (expect-error "ordered ISO 8601" (lambda () (langfuse:list-user-traces :dev "a@b.c" *to* *from*)))
    (expect-error "ordered ISO 8601"
                  (lambda () (langfuse:list-user-traces :dev "a@b.c" "2026-11-27T07:37:00Zjunk" *to*)))
    (expect-error "ordered ISO 8601"
                  (lambda () (langfuse:list-user-traces :dev "a@b.c" "2026-11-27T07:37:00" *to*)))
    (expect-error "nonblank" (lambda () (langfuse:list-named-traces :prod " " *from* *to*)))
    (expect-error "" (lambda () (langfuse:list-named-traces :prod "x" *from* *to* :limit 101)))
    (expect-error "TRACE-ID" (lambda () (langfuse:inspect-trace :prod "../traces")))))

(defun test-trace-list ()
  (let ((seen nil))
    (with-fake-get ((lambda (environment path query)
                      (setf seen (list environment path query))
                      (parse-json "{\"data\":[{\"id\":\"t1\",\"name\":\"n\",\"input\":\"secret\",\"userId\":\"u\"}],
                                    \"meta\":{\"totalItems\":1}}")))
      (let ((result (langfuse:list-user-traces :dev "a@b.c" *from* *to* :limit 5)))
        (assert (equal '(:dev "traces") (subseq seen 0 2)))
        (assert (equal "core" (cdr (assoc "fields" (third seen) :test #'equal))))
        (assert (equal "a@b.c" (cdr (assoc "userId" (third seen) :test #'equal))))
        ;; Content and unlisted fields stay out unless asked for.
        (assert (equal "t1" (jget result "data" 0 "id")))
        (assert (null (nth-value 1 (gethash "input" (jget result "data" 0)))))
        (assert (null (nth-value 1 (gethash "userId" (jget result "data" 0)))))
        (assert (= 1 (jget result "meta" "totalItems"))))
      (let ((result (langfuse:list-named-traces :prod "n" *from* *to* :include-content t)))
        (assert (equal "core,io" (cdr (assoc "fields" (third seen) :test #'equal))))
        (assert (equal "secret" (jget result "data" 0 "input")))))
    (with-fake-get ((lambda (&rest args) (declare (ignore args)) (parse-json "{\"data\":null}")))
      (expect-error "\"data\" array" (lambda () (langfuse:list-user-traces :dev "u" *from* *to*))))))

(defun test-inspect-trace ()
  (with-fake-get ((lambda (&rest args)
                    (declare (ignore args))
                    (obj "id" "t1" "name" "webapp_agent_send_message"
                         "observations"
                         (vector (obj "id" "o1" "type" "SPAN" "name" "http.request")
                                 (obj "id" "o2" "type" "GENERATION" "name" "llm"
                                      "output" (make-string 5000 :initial-element #\x))
                                 (obj "id" "o3" "type" "SPAN" "name" "tool:search")
                                 (obj "id" "o4" "type" "SPAN" "name" "response")))))
    (let ((result (langfuse:inspect-trace :prod "t1")))
      (assert (= 4 (jget result "observationCount")))
      (assert (= 3 (jget result "relevantObservationCount")))
      (assert (equalp #("o2" "o3" "o4") (map 'vector (lambda (o) (jget o "id")) (jget result "observations"))))
      (assert (null (jget result "observationsTruncated"))))
    (let ((result (langfuse:inspect-trace :prod "t1" :product-only nil :limit 2 :include-content t)))
      (assert (= 2 (length (jget result "observations"))))
      (assert (eq t (jget result "observationsTruncated")))
      ;; Content is capped.
      (assert (< (length (jget result "observations" 1 "output")) 4100)))))

(defun run-tests ()
  (test-validation)
  (test-trace-list)
  (test-inspect-trace)
  (format t "Langfuse skill tests passed.~%"))
