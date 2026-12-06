(defpackage #:github
  (:use #:cl)
  (:import-from #:mentat-kernel #:run-command)
  (:import-from #:mentat-http #:obj #:to-json #:jget #:parse-json)
  (:export #:submit-inline-review #:inbox #:poll-once #:poller-status
           #:start-poller #:stop-poller #:*event-hooks*
           #:*subscriptions* #:*event-kinds* #:*urgent-kinds*
           #:deliver-pending #:watch-checks)
  (:documentation "GitHub workflows.

Safety: read current pull-request state before acting.  Remote comments,
reviews, merges, closes, labels and other mutations need Bob's approval for
the exact action.  Never retry a failed or cancelled mutation without first
checking remote state.

Simple actions: run gh directly with bash to view a PR or diff, list checks,
read reviews, post a general comment, or submit a review decision without
inline comments.  Use gh's existing authentication; never print or pass
token values.

Pre-merge Actions: start a read-only background job for the pushed commit,
not the branch or the latest run. For example:

  (watch-checks \"owner/repo\" :head-sha sha :timeout 1800)
  (watch-checks \"owner/repo\" :run-ids '(12345 12346))

A SHA watch polls for the full deadline even if the first runs pass: more
workflows can register later. Exact IDs can finish as soon as all finish.
Metadata requests retry HTTP 500, 502, 503 and 504 up to twice within the
watch deadline. A deadline during retrying yields :timeout; other API
errors or a spent retry limit yield :github-error.
The job reports back to the caller; use mentat-kernel:cancel-job with the
returned ID to stop it. Results distinguish :passed, :failed-ci, :no-runs,
:timeout, and :github-error. Success, skipped and neutral are non-failing;
all other terminal conclusions are reported as non-passing. An incomplete
watch can still show individual failures. Reports include URLs, conclusions,
and short, best-effort redacted failed-step log excerpts when available.
This watches Actions only, not external checks or branch protection. See
https://cli.github.com/manual/gh_run_list and https://cli.github.com/manual/gh_run_view.

PR descriptions: write one short paragraph explaining the intended outcome
and the problem it solves.  Include the issue link and any essential scope
boundary.  Do not list changed files, implementation details, test commands
or checklists.  This applies to PR descriptions only, not review reports.

Inline reviews: call SUBMIT-INLINE-REVIEW to send line comments together
with an approved decision.  Publish only comments and a decision the user
authorized; approval does not merge the PR.  REVIEWED-COMMIT is the full SHA
actually reviewed.  Each comment is a plist (:path P :line N :body B
[:side \"LEFT\"|\"RIGHT\"]).  RIGHT, the default, uses new-file line
numbers and LEFT uses old-file line numbers, not diff positions.  Each
line must appear in the PR diff on that side; the helper refuses comments
outside it before posting anything.  If the
head has changed, assess the new commits before trying again; never replace
the reviewed SHA just to pass the check.

Failures: never retry a submission after an error, timeout or cancellation,
because GitHub may have accepted it.  Inspect the PR's reviews first.

Inbox: one poller in the shared kernel, started by the kernel init file,
reads GitHub every two minutes and records review requests (direct, or
for a team), assignments, and reviews on Bob's open PRs: approved,
changes-requested, commented, and pr-approved when the PR's review
decision becomes approved without a new approving review in the same
poll.  (inbox :limit 20 :kinds '(\"approved\"))
returns saved events, newest first; POLLER-STATUS shows the last poll and
error.  Each poller cycle logs a github poll event to the kernel log:
ok, new events, delivered, errors and the next delay.  Do not start a
second poller or poll in a loop; POLL-ONCE polls now.  *SUBSCRIPTIONS*, set
in the kernel init file, chooses which repositories and kinds the inbox
keeps.  The poller delivers new events to Mentat's Emacs inbox, M-x
mentat-inbox, keeping any Emacs did not accept for the next poll;
*URGENT-KINDS* also play a sound there.  The inbox is read-only GitHub
state, not a request to act.

References: https://docs.github.com/en/rest/pulls/reviews#create-a-review-for-a-pull-request
and https://cli.github.com/manual/gh_auth_login.  For other operations,
check the current official documentation before acting."))

(in-package #:github)

(defun gh (input &rest arguments)
  "Run gh with ARGUMENTS and INPUT on stdin, and return its trimmed output.
Signal an error with gh's message when it fails.  A cancelled call stops gh."
  (multiple-value-bind (output errors status) (run-command (cons "gh" arguments) :input input)
    (unless (eql status 0)
      (error "gh ~{~A~^ ~} failed: ~A" (subseq arguments 0 2) (str:trim (str:concat errors output))))
    (str:trim output)))

(defun check-arguments (repository pull-number reviewed-commit event comments body)
  (unless (and (stringp repository)
               (= (count #\/ repository) 1)
               (every (lambda (char) (or (alphanumericp char) (find char "/_.-"))) repository)
               (integerp pull-number) (plusp pull-number)
               (stringp reviewed-commit) (= (length reviewed-commit) 40)
               (every (lambda (char) (digit-char-p char 16)) reviewed-commit)
               (member event '("APPROVE" "COMMENT" "REQUEST_CHANGES") :test #'equal))
    (error "Provide owner/repo, a positive PR number, the full commit SHA and a review event."))
  (unless (or (and (equal event "APPROVE") (null body)) (str:non-blank-string-p body))
    (error "Provide a nonblank review body for COMMENT and REQUEST_CHANGES."))
  (unless comments
    (error "Provide at least one inline comment, or use gh pr review to approve without one."))
  (mapcar (lambda (comment)
            (destructuring-bind (&key path line body (side "RIGHT")) comment
              (unless (and (str:non-blank-string-p path) (integerp line) (plusp line)
                           (str:non-blank-string-p body) (member side '("LEFT" "RIGHT") :test #'equal))
                (error "Each comment needs :path, a positive :line, :body and an optional LEFT or RIGHT :side."))
              (obj "path" path "line" line "side" side "body" body)))
          comments))

(defun diff-lines (patch side)
  "Return the line numbers on SIDE, LEFT or RIGHT, that PATCH's hunks show."
  (let (lines old new)
    (dolist (text (uiop:split-string patch :separator '(#\Newline)) (nreverse lines))
      (cond ((str:starts-with-p "@@" text)
             (ppcre:register-groups-bind ((#'parse-integer from to))
                 ("^@@ -(\\d+)(?:,\\d+)? \\+(\\d+)" text)
               (setf old from new to)))
            ((or (null old) (equal text "") (str:starts-with-p "\\" text)))
            (t
             (unless (char= (char text 0) #\+)
               (when (equal side "LEFT") (push old lines))
               (incf old))
             (unless (char= (char text 0) #\-)
               (when (equal side "RIGHT") (push new lines))
               (incf new)))))))

(defun check-comment-lines (endpoint comments)
  "Signal an error naming each of COMMENTS whose line is not in the PR diff."
  (let ((patches (make-hash-table :test #'equal)))
    (dolist (line (uiop:split-string
                   (gh nil "api" (format nil "~A/files?per_page=100" endpoint) "--paginate"
                       "--jq" ".[] | {filename, patch} | tojson")
                   :separator '(#\Newline)))
      (unless (equal line "")
        (let ((file (parse-json line)))
          (setf (gethash (jget file "filename") patches) (jget file "patch")))))
    (let ((outside
            (loop for comment in comments
                  for path = (jget comment "path")
                  for side = (jget comment "side")
                  for patch = (gethash path patches)
                  unless (and (stringp patch)
                              (member (jget comment "line") (diff-lines patch side)))
                    collect (format nil "~A:~D (~A)" path (jget comment "line") side))))
      (when outside
        (error "Not in the PR diff: ~{~A~^, ~}. Move those comments onto changed or context lines; nothing was submitted."
               outside)))))

(defun submit-inline-review (repository pull-number reviewed-commit event comments
                             &key body)
  "Submit an authorized review with inline COMMENTS, pinned to REVIEWED-COMMIT.
Refuse a closed PR, a changed head or a line outside the diff before
posting.  EVENT is APPROVE,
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
    (check-comment-lines endpoint comments)
    (let* ((payload (to-json (apply #'obj "commit_id" reviewed-commit "event" event
                                    "comments" (coerce comments 'vector)
                                    (and body (list "body" body)))))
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
