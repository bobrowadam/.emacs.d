;;;; tests.lisp --- Offline tests for page parsing, designators and fetching

(defpackage #:web-tests
  (:use #:cl)
  (:export #:run-tests))

(in-package #:web-tests)

(defun check (expected actual)
  (assert (equalp expected actual) () "Expected ~S, got ~S." expected actual))

(defmacro with-request ((function) &body body)
  "Run BODY with mentat-http:request replaced by FUNCTION and fresh page state."
  (let ((saved (gensym)) (saved-auth (gensym)))
    `(let ((,saved (fdefinition 'mentat-http:request))
           (,saved-auth (fdefinition 'web::jina-authorization))
           (web::*pages* (make-hash-table :test #'equal))
           (web::*last* #()))
       (unwind-protect
            (progn (setf (fdefinition 'mentat-http:request) ,function
                         (fdefinition 'web::jina-authorization) (constantly nil))
                   ,@body)
         (setf (fdefinition 'mentat-http:request) ,saved
               (fdefinition 'web::jina-authorization) ,saved-auth)))))

(defun jina-body (title text)
  (format nil "Title: ~A~%URL Source: https://example.com/~A~%~%Markdown Content:~%~A" title title text))

(defun test-headings ()
  ;; Fenced code is not a heading, and link targets and anchors are dropped.
  (let ((text (format nil "# Top~%intro~%```~%# not a heading~%```~%## [Sub](https://x) ¶~%body")))
    (check '((1 "Top" 0) (2 "Sub" 36)) (web::parse-headings text))))

(defun test-parse-jina ()
  (let ((page (web::parse-jina "https://requested" (jina-body "doc" (format nil "# A~%text")))))
    (check "doc" (web::page-title page))
    (check "https://example.com/doc" (web::page-url page))
    (check '((1 "A" 0)) (web::page-headings page)))
  ;; A body without Jina's header is the whole text, titled by its URL.
  (check "https://plain" (web::page-title (web::parse-jina "https://plain" "just text"))))

(defun test-fetch ()
  (let ((calls 0))
    (with-request ((lambda (method url &rest options)
                     (declare (ignore method options))
                     (incf calls)
                     (if (search "bad" url)
                         (error "connection refused")
                         (jina-body "good" (format nil "# Good~%alpha beta alpha")))))
      ;; One URL returns its page and is cached; a scheme is added.
      (let ((page (web:fetch "example.com/good")))
        (check "good" (web::page-title page))
        (check 1 calls)
        (assert (eq page (web:fetch "https://example.com/good")))
        (check 1 calls))
      ;; A list fetches each URL, puts failures in place and numbers the results.
      (let ((pages (web:fetch '("https://example.com/good" "https://example.com/bad"))))
        (check 2 (length pages))
        (assert (web::page-p (first pages)))
        (assert (web::fetch-failure-p (second pages)))
        (assert (search "connection refused" (web::fetch-failure-message (second pages))))
        (assert (eq (first pages) (web::page 1)))
        (assert (handler-case (progn (web::page 2) nil) (error () t)))
        (assert (handler-case (progn (web::page 3) nil) (error () t))))
      ;; One failing URL signals an error instead of a failure object.
      (assert (handler-case (progn (web:fetch "https://example.com/bad") nil) (error () t)))
      ;; Readers take any designator.
      (check (length (format nil "# Good~%alpha beta alpha")) (web:page-size 1))
      (check 2 (let ((*standard-output* (make-broadcast-stream)))
                 (web:page-find "https://example.com/good" "alpha"))))))

(defun test-sse-events ()
  (let ((events (web::sse-events (format nil "event: x~%data: {\"type\":\"a\"}~%~%data: not json~%data: {\"type\":\"b\"}~%"))))
    (check '("a" nil "b") (mapcar (lambda (event) (and event (mentat-http:jget event "type"))) events))))

(defun run-tests ()
  (test-headings)
  (test-parse-jina)
  (test-fetch)
  (test-sse-events)
  :passed)
