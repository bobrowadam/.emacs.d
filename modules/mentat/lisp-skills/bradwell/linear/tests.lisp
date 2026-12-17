;;;; tests.lisp --- Offline tests for the Linear skill

(defpackage #:bradwell-linear-tests
  (:use #:cl)
  (:import-from #:mentat-http #:parse-json)
  (:export #:run-tests))

(in-package #:bradwell-linear-tests)

(defun expect-error (message thunk)
  (let ((condition (handler-case (progn (funcall thunk) nil)
                     (error (condition) condition))))
    (assert (and condition (search message (princ-to-string condition)))
            (condition) "Expected an error containing ~S, got ~S." message condition)))

(defun run-tests ()
  ;; Distinguish a legitimate empty result from an API or schema failure.
  (assert (equalp #() (linear:connection-nodes
                      (linear::response-field
                       (parse-json "{\"data\":{\"searchIssues\":{\"nodes\":[]}}}")
                       "searchIssues"))))
  (expect-error "team not found"
                (lambda ()
                  (linear::response-field
                   (parse-json "{\"data\":{\"issue\":{}},\"errors\":[{\"message\":\"team not found\"}]}")
                   "issue")))
  (expect-error "no result for issue"
                (lambda ()
                  (linear::response-field (parse-json "{\"data\":{\"issue\":null}}") "issue")))
  (expect-error "no nodes"
                (lambda () (linear::connection-nodes (parse-json "{\"nodes\":null}"))))
  ;; Invalid inputs must fail before attempting authentication or a request.
  (expect-error "nonblank string" (lambda () (linear:search-issues "  ")))
  (expect-error "integer from 1 to 100" (lambda () (linear:assigned-issues :limit 101)))
  (expect-error "nonempty list" (lambda () (linear:assigned-issues :state-types '("Todo"))))
  (expect-error "nonempty list" (lambda () (linear:assigned-issues :state-types nil :cycle t)))
  ;; The cycle filter narrows the state filter instead of replacing it.
  (assert (equal "{\"state\":{\"type\":{\"in\":[\"unstarted\"]}},\"cycle\":{\"isActive\":{\"eq\":true}}}"
                 (mentat-http:to-json (linear::assigned-filter '("unstarted") t))))
  (assert (null (mentat-http:jget (linear::assigned-filter '("started") nil) "cycle")))
  ;; Status changes resolve exactly one state, by ID or name.
  (let ((states (parse-json "[{\"id\":\"s1\",\"name\":\"Todo\"},{\"id\":\"s2\",\"name\":\"Done\"},{\"id\":\"s3\",\"name\":\"done\"}]")))
    (assert (equal "s1" (mentat-http:jget (linear::find-state states "todo") "id")))
    (assert (equal "s2" (mentat-http:jget (linear::find-state states "s2") "id")))
    (expect-error "More than one" (lambda () (linear::find-state states "Done")))
    (expect-error "No workflow state" (lambda () (linear::find-state states "Shipped"))))
  ;; Only my own identical comment blocks a repost.
  (let ((comments (parse-json "[{\"body\":\"Fixed in #12\\n\",\"user\":{\"isMe\":true}},{\"body\":\"Thanks\",\"user\":{\"isMe\":false}}]")))
    (assert (linear::posted-before-p comments "  Fixed in #12"))
    (assert (not (linear::posted-before-p comments "Thanks")))
    (assert (not (linear::posted-before-p comments "Fixed in #13"))))
  ;; A document title already on the issue blocks a duplicate.
  (let ((documents (parse-json "[{\"title\":\"Delivery plan \"}]")))
    (assert (linear::titled-before-p documents "delivery plan"))
    (assert (not (linear::titled-before-p documents "Rollout"))))
  (expect-error "document content" (lambda () (linear:create-document "BRA-1" "Plan" " ")))
  ;; HTTP errors carry Linear's GraphQL message.
  (assert (equal "Entity not found" (linear::error-message "{\"errors\":[{\"message\":\"Entity not found\"}]}")))
  (assert (null (linear::error-message "<html>bad gateway</html>")))
  (expect-error "comment body" (lambda () (linear:add-comment "BRA-1" " ")))
  ;; Description edits compare with the text read, treating NIL as empty.
  (assert (linear::same-description-p nil ""))
  (assert (linear::same-description-p (format nil "Text~%") " Text"))
  (assert (not (linear::same-description-p "Text" "Other")))
  (expect-error "nonblank string" (lambda () (linear:set-description "BRA-1" nil " ")))
  ;; Attachment downloads send the Linear key only to Linear's upload host.
  (dolist (url '("http://uploads.linear.app/a" "https://uploads.linear.app.evil.test/a"
                 "https://uploads.linear.app:8443/a" "https://uploads.linear.app/"
                 "https://uploads.linear.app/a b"))
    (expect-error "must use https://uploads.linear.app/"
                  (lambda () (linear:download-attachment url))))
  (format t "Linear skill tests passed.~%"))
