(defpackage #:github
  (:use #:cl)
  (:export #:submit-inline-review)
  (:documentation "GitHub workflows.

Safety: read current pull-request state before acting.  Remote comments,
reviews, merges, closes, labels and other mutations need Bob's approval for
the exact action.  Never retry a failed or cancelled mutation without first
checking remote state.

Simple actions: run gh directly with bash to view a PR or diff, list checks,
read reviews, post a general comment, or submit a review decision without
inline comments.  Use gh's existing authentication; never print or pass
token values.

PR descriptions: write one short paragraph explaining the intended outcome
and the problem it solves.  Include the issue link and any essential scope
boundary.  Do not list changed files, implementation details, test commands
or checklists.  This applies to PR descriptions only, not review reports.

Inline reviews: call SUBMIT-INLINE-REVIEW to send line comments together
with an approved decision.  Publish only comments and a decision the user
authorized; approval does not merge the PR.  REVIEWED-COMMIT is the full SHA
actually reviewed.  Each comment is a plist (:path P :line N :body B
[:side \"LEFT\"|\"RIGHT\"]).  RIGHT, the default, uses new-file line
numbers and LEFT uses old-file line numbers, not diff positions.  If the
head has changed, assess the new commits before trying again; never replace
the reviewed SHA just to pass the check.

Failures: never retry a submission after an error, timeout or cancellation,
because GitHub may have accepted it.  Inspect the PR's reviews first.

References: https://docs.github.com/en/rest/pulls/reviews#create-a-review-for-a-pull-request
and https://cli.github.com/manual/gh_auth_login.  For other operations,
check the current official documentation before acting."))

(in-package #:github)

(defun json (value stream)
  "Write VALUE as JSON: a string, an integer, or a list of plists or values."
  (cond ((stringp value)
         (write-char #\" stream)
         (loop for char across value
               do (case char
                    (#\" (write-string "\\\"" stream))
                    (#\\ (write-string "\\\\" stream))
                    (t (if (< (char-code char) 32)
                           (format stream "\\u~4,'0X" (char-code char))
                           (write-char char stream)))))
         (write-char #\" stream))
        ((integerp value) (format stream "~D" value))
        ((keywordp (first value))
         (write-char #\{ stream)
         (loop for (key item) on value by #'cddr
               for first = t then nil
               unless first do (write-char #\, stream)
               do (json (string-downcase (substitute #\_ #\- (symbol-name key))) stream)
                  (write-char #\: stream)
                  (json item stream))
         (write-char #\} stream))
        (t
         (write-char #\[ stream)
         (loop for (item . rest) on value
               do (json item stream)
                  (when rest (write-char #\, stream)))
         (write-char #\] stream))))

(defun gh (input &rest arguments)
  "Run gh with ARGUMENTS and INPUT on stdin, and return its trimmed output.
Signal an error with gh's message when it fails.  A cancelled call stops gh."
  (let ((process (uiop:launch-program (cons "gh" arguments)
                                      :input :stream :output :stream
                                      :error-output :stream
                                      :external-format :utf-8)))
    (unwind-protect
         (progn
           (with-open-stream (stdin (uiop:process-info-input process))
             (when input (write-string input stdin)))
           (let ((output (uiop:slurp-stream-string (uiop:process-info-output process)))
                 (errors (uiop:slurp-stream-string (uiop:process-info-error-output process))))
             (unless (zerop (uiop:wait-process process))
               (error "gh ~{~A~^ ~} failed: ~A" (subseq arguments 0 2)
                      (string-trim '(#\Space #\Newline) (concatenate 'string errors output))))
             (string-trim '(#\Space #\Newline) output)))
      (when (uiop:process-alive-p process)
        (uiop:terminate-process process))
      (uiop:close-streams process))))

(defun blankp (string)
  (or (not (stringp string)) (string= (string-trim '(#\Space #\Tab #\Newline) string) "")))

(defun check-arguments (repository pull-number reviewed-commit event comments body)
  (unless (and (stringp repository)
               (= (count #\/ repository) 1)
               (every (lambda (char) (or (alphanumericp char) (find char "/_.-"))) repository)
               (integerp pull-number) (plusp pull-number)
               (stringp reviewed-commit) (= (length reviewed-commit) 40)
               (every (lambda (char) (digit-char-p char 16)) reviewed-commit)
               (member event '("APPROVE" "COMMENT" "REQUEST_CHANGES") :test #'equal))
    (error "Provide owner/repo, a positive PR number, the full commit SHA and a review event."))
  (unless (or (and (equal event "APPROVE") (null body)) (not (blankp body)))
    (error "Provide a nonblank review body for COMMENT and REQUEST_CHANGES."))
  (unless comments
    (error "Provide at least one inline comment, or use gh pr review to approve without one."))
  (mapcar (lambda (comment)
            (destructuring-bind (&key path line body (side "RIGHT")) comment
              (unless (and (not (blankp path)) (integerp line) (plusp line)
                           (not (blankp body)) (member side '("LEFT" "RIGHT") :test #'equal))
                (error "Each comment needs :path, a positive :line, :body and an optional LEFT or RIGHT :side."))
              (list :path path :line line :side side :body body)))
          comments))

(defun submit-inline-review (repository pull-number reviewed-commit event comments
                             &key body)
  "Submit an authorized review with inline COMMENTS, pinned to REVIEWED-COMMIT.
Refuse a closed PR or a changed head before posting.  EVENT is APPROVE,
COMMENT or REQUEST_CHANGES.  Return a plist with :state, :url and :comments,
a list of (path url).  Never retry a failed or cancelled call."
  (let* ((comments (check-arguments repository pull-number reviewed-commit event comments body))
         (endpoint (format nil "repos/~A/pulls/~D" repository pull-number))
         (pull (gh nil "api" endpoint "--jq" ".state + \" \" + .head.sha"))
         (space (position #\Space pull))
         (state (subseq pull 0 space))
         (head (subseq pull (1+ space))))
    (unless (equal state "open")
      (error "The PR is ~A; nothing was submitted." state))
    (unless (equal head reviewed-commit)
      (error "PR head changed: reviewed ~A, current ~A. Nothing was submitted."
             reviewed-commit head))
    (let* ((payload (with-output-to-string (stream)
                      (json (append (list :commit-id reviewed-commit :event event
                                          :comments comments)
                                    (and body (list :body body)))
                            stream)))
           (review (handler-case
                       (gh payload "api" (format nil "~A/reviews" endpoint)
                           "--method" "POST" "--input" "-"
                           "--jq" "(.id|tostring) + \" \" + .state + \" \" + .html_url")
                     (error (condition)
                       (error "Review submission failed: ~A It may have reached GitHub; inspect the PR's reviews before retrying."
                              condition))))
           (fields (uiop:split-string review :separator " "))
           (url (third fields)))
      (handler-case
          (list :state (second fields) :url url
                :comments (mapcar (lambda (line) (uiop:split-string line :separator " "))
                                  (remove "" (uiop:split-string
                                              (gh nil "api" (format nil "~A/reviews/~A/comments?per_page=100"
                                                                    endpoint (first fields))
                                                  "--paginate" "--jq" ".[] | .path + \" \" + .html_url")
                                              :separator '(#\Newline))
                                          :test #'equal)))
        (error (condition)
          (error "Review submitted: ~A (~A), but reading its comments failed: ~A Do not resubmit."
                 url (second fields) condition))))))
