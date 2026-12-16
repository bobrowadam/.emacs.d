(defpackage #:github
  (:use #:cl)
  (:import-from #:mentat-kernel #:run-command #:emacs-eval #:session-directory)
  (:import-from #:mentat-http #:obj #:to-json #:jget #:parse-json)
  (:export #:submit-inline-review #:present-review #:inbox #:poll-once #:poller-status
           #:*event-hooks* #:*subscriptions* #:*event-kinds* #:*urgent-kinds*
           #:watch-checks)
  (:documentation "GitHub workflows and code review.

Safety: read current pull-request state before acting.  Remote comments,
reviews, merges, closes, labels and other mutations need Bob's approval for
the exact action.  Never retry a failed or cancelled mutation without first
checking remote state.

Use authenticated gh directly for PRs, diffs, checks, reviews and general
comments. Never print or pass tokens.  Submit review decisions, including
a plain approval with no comments, with SUBMIT-INLINE-REVIEW, which pins
the reviewed SHA; `gh pr review --approve` pins no commit.  Re-review new
commits if the head moved. Approval does not merge.

After pushing, start a read-only check watch on the SHA from `git rev-parse
HEAD` run AFTER the push finishes, never in parallel or by branch/latest run.
It reports back; stop with mentat-kernel:cancel-job and the returned ID.
Never wait on it with WAIT-JOB or poll JOB-RESULT: the watch runs its whole
timeout to catch late runs, so a wait blocks the turn for up to 30 minutes
and Bob has to interrupt it.  Finish the remaining work and the report
without it, even when a task asks for the CI result: report what `gh pr
checks PR` shows now, pending included, and let the watch report later.
If JOB-RESULT loses the job after restart, read `gh pr checks PR` instead.
Right after pushing, also run `gh pr view PR --json mergeable`: on a
CONFLICTING PR GitHub can't build the merge ref, so pull_request
workflows never start and the watch ends NO-RUNS only after its whole
timeout.  Resolve the conflict first, then watch the new head.
In `gh pr checks`, failures whose names still show `${{ matrix.* }}` come
from a run cancelled before its matrix expanded, not from failing code:
confirm with `gh run view RUN --json conclusion,headSha` and report them
as cancelled.  They stay listed until that run is rerun with
`gh run rerun RUN`; don't claim another run of the same jobs passed
unless you read it.

  (watch-checks \"owner/repo\" :head-sha sha :timeout 1800)

PR descriptions: follow (doc 'writing).  Bob wants one short paragraph
on the intended outcome and the problem it solves, with the issue link and
any essential scope boundary, and no file lists, test commands or
checklists.  Write the body to a temp file and pass --body-file: bash
misparses a quoted heredoc inside $(...) when the body has an
apostrophe, and the command fails before reaching GitHub.
Check every claim against the branch before creating the PR: run git
diff --name-only origin/BASE...HEAD for scope claims such as other
services being untouched, and take follow-up plans from the latest
decision in the ledger or the issue, not from a branch, worktree, session
or issue title, which can keep a superseded plan.
When updating an existing PR's body, rewrite it to that shape rather than
extending its sections.

Before taking a PR out of draft, remove aids added only for hand-testing,
such as dev-only buttons, inline timings or local-dev switches; list the
branch's commits and restore files only they touched, since gated
dev-only code still lands in review.  Then wait for CI on the final
pushed commit before running `gh pr ready`.

For Bradwell's Require Linear Issue check, run `gh pr view PR --json
body,comments` after creation. Verify the intended issue URLs in the body
and look for the Linear integration's comment before proposing another.
The check needs a comment with a linear.app/.../issue/ URL. A review URL
or an issue ID in the branch, title or body does not count. Confirm the
check passed with `gh pr checks PR` before reporting readiness.
To move a PR to another issue, put the new ID in the title and the new
issue URL in the body; the Linear integration edits its existing comment
to add the new issue within about 20 seconds and the check reruns on the
edit. The comment keeps an issue still named in the branch; report that
rather than renaming a pushed branch unasked.

For an unspecified reviewer, use git log -L on changed lines, then recent
file authors. Confirm the login via gh pr list --search \"author:LOGIN\"
before --reviewer; never request Bob. Say who and why. In Bradwell,
\"teamgist\" or \"the auto approval\" means gh pr edit PR --add-reviewer
tbradwell (auto-approval within a minute). Its workflow approves without
reading the diff, so report it as an approval, not a review. Removing a
reviewer leaves their CHANGES_REQUESTED review blocking the merge, so when
Bob replaces that reviewer, dismiss it with gh api -X PUT
repos/R/pulls/PR/reviews/ID/dismissals -f event=DISMISS -f message=WHY
and recheck reviewDecision. Put the
extracted change of a binary-only diff, such as DOCX XML, in the PR body
so the record shows what changed. CI deploys a preview with
--label preview on gh pr create or gh pr edit PR --add-label preview.

To find the work behind a referenced issue ID, run gh pr list --search
ID --state all, then git fetch and read files with git show
origin/main:PATH. A task worktree can predate the merge, so a local grep
misses it.

Before resolving a PR's conflicts, read its base with gh pr view PR --json
baseRefName and test against that base with git merge-tree --write-tree
--name-only HEAD origin/BASE: a PR stacked on a teammate's branch keeps
an add/add conflict after a clean rebase onto main when the branch
carries the base's commits under new SHAs.  If the branch already holds
the base PR's work, propose retargeting it with gh pr edit PR --base main
rather than asking the teammate to rebase.  Resolve a conflict on a
pushed PR branch by merging origin/BASE into it, not rebasing, even when
the repository's AGENTS.md says to rebase: Bob prefers a merge that
needs no force-push and keeps reviewers' SHAs.  Push a rewritten branch
with --force-with-lease=BRANCH:OLD-SHA, only after Bob approves the
force-push.

Inbox events are read-only, not requests to act. One shared kernel-init
poller checks every two minutes; never start another or poll in a loop.
Use POLL-ONCE for one refresh, POLLER-STATUS for health and
(inbox :limit 20 :kinds '(\"approved\")) for saved events newest first.
It tracks direct/team review requests, assignments and reviews on Bob's
open PRs: approved, changes-requested, commented, or pr-approved for an
approved decision without a new approving review in that poll.
*SUBSCRIPTIONS* in kernel init selects repos and kinds. New events go to
M-x mentat-inbox and *EVENT-HOOKS*; *URGENT-KINDS* also play a sound.

References: https://docs.github.com/en/rest/pulls/reviews#create-a-review-for-a-pull-request
and https://cli.github.com/manual/gh_auth_login.  For other operations,
check the current official documentation before acting.

Before calling a PR ready, verify its live head, relevant approvals,
unresolved feedback (including inline comments) and checks. Read:
- references/review-validation.md before reviewing code, validating fixes,
  investigating CI failures or comparing overlapping PRs.
- references/merge-risk-review.md before judging what an infra, tooling or
  dependency PR can damage outside its own feature.
- references/review-feedback.md before triaging feedback, planning fixes,
  merging or reporting readiness on Bob's PRs. Account for every thread.
- references/review-publication.md before starting review sessions,
  sweeping for unhandled review requests, presenting findings, submitting
  reviews, reporting review status, recovering reviews or closing review
  worktrees. PRESENT-REVIEW is local only; SUBMIT-INLINE-REVIEW publishes
  only explicitly authorized comments and decisions at the reviewed SHA."))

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
posting.  EVENT is APPROVE, COMMENT or REQUEST_CHANGES.  COMMENTS may be
NIL, as for a plain approval.  Return a plist with :state, :url and :comments,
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
    (when comments (check-comment-lines endpoint comments))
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
