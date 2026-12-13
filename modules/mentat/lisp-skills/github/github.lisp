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

Simple actions: run gh directly with bash to view a PR or diff, list checks,
read reviews, post a general comment, or submit a review decision without
inline comments.  Use gh's existing authentication; never print or pass
token values.  gh pr review --approve pins no commit, so in the same
command first check that the PR is open and its full head SHA equals the
reviewed SHA, and approve only if it does; a moved head needs a
re-review of the new commits, not a blind approval.

Pre-merge Actions: start a read-only background job for the pushed commit,
not the branch or the latest run, with WATCH-CHECKS.  It reports back to
the caller; stop it with mentat-kernel:cancel-job and the returned ID.
Pass the SHA printed by git rev-parse HEAD after the push finished, never
one computed in a tool call issued alongside the push: the parallel call
can read the old head and watch the previous commit's checks.
A kernel restart discards jobs, so if JOB-RESULT reports no such job, read
the final state with gh pr checks PR instead of restarting the watch.

  (watch-checks \"owner/repo\" :head-sha sha :timeout 1800)

PR descriptions: follow (doc 'writing).  Bob wants one short paragraph
on the intended outcome and the problem it solves, with the issue link and
any essential scope boundary, and no file lists, test commands or
checklists.

Reviewers: when Bob asks to add a reviewer without naming one, pick the
recent author of the changed lines with git log -L on the edited range,
falling back to the file's recent authors.  Git author names can differ
from GitHub logins, so confirm the login from a recent PR with gh pr list
--search \"author:LOGIN\" before passing --reviewer, and never request
Bob himself.  Name the reviewer and why in the reply.  In the Bradwell
monorepo, \"teamgist\" or \"the auto approval\" means requesting tbradwell:
gh pr edit PR --add-reviewer tbradwell triggers the tbradwell
auto-approve workflow, which approves within a minute.  A Bradwell preview
environment comes from the preview label: pass --label preview to gh pr
create, or gh pr edit PR --add-label preview, and the PR's CI deploys it.

Review validation: read (doc 'bradwell-dev) before validating, and run
a review checkout's tests through the repository's dev skill when one
exists, such as bradwell-dev:TEST with SERVICE \"client\" for client-only
Vitest changes, rather than hand-rolled npm ci, vitest, pytest or jest
jobs: a fresh review worktree lacks node_modules, the built @bradwell/*
packages and CI's dummy settings, and the dev skill also gives the
type-check step that follows.  Run that type-check as a kernel job too;
START-JOB takes a job name before the function, so a one-argument call
fails:

  (mentat-kernel:start-job \"tsc\"
    (lambda () (uiop:run-program \"cd client && npx tsc --noEmit -p .; echo EXIT=$?\"
                 :output :string :error-output :output :ignore-error-status t
                 :directory wt))
    :directory wt)

then (mentat-kernel:wait-job ID :timeout 580), since the lisp tool caps a
call at 600 seconds.  When a PR moves a server-side rule to the client,
such as a time threshold, check whose clock and data the client compares:
a client using Date.now() against a server timestamp acts early on a
skewed clock, and a check placed in a shared read path also runs on every
background poll, not just on load.  When the change calls an external
API, check its assumptions with read-only live requests, such as field
names, sort order and whether a limit truncates the results: mocked tests
only confirm what the author expected.  Before reporting a suspected
regression, prove it: write a scratch test for the input, run it on
the PR's file, then copy the base version beside it with git show
BASE:PATH > zzold.ts, point a copy of the test at ./zzold and run that
too, so one checkout's setup shows the before and after without a
second worktree; delete the scratch files and report both results.
Also check what the old code ignored that the new code now reads, such
as text inside tracked deletions: widening a reader is a common source
of regressions the author's tests never cover.  When a PR relies on a
pinned dependency's behavior, such as a vendored editor library
round-tripping a new attribute, read its source at the pinned release
tag with git show TAG:PATH in the library's repository rather than
checking a tag out, which moves another checkout's HEAD; then prove the
behavior with a scratch .mjs outside the repository that imports the
package's dist by absolute path from the review worktree's
node_modules, after checking its package.json version: the primary
checkout's node_modules may hold an older release.  Absence of a
property on save is a common loss, as in serializers that write
VALUE || undefined and so drop an explicit false.  Read a failed check's assertions
with gh run view --job JOB_ID --log-failed, piped through grep for FAIL
and AssertionError; gh api .../actions/jobs/ID/logs refuses colored
output unless you pass --allow-escape-sequences.  When a PR changes a
function's arguments, grep the whole test tree for exact-argument
assertions on it, such as toHaveBeenCalledWith: tests in other suites
that the author didn't run fail only on a CI shard.  After rebasing a
branch onto main, rerun its new tests before pushing: main may have
changed a call's arguments, such as adding an AbortSignal, which breaks
the branch's exact-argument assertions without a conflict.  When a review
names sibling PRs, list each one's files with gh pr view N --json files,
fetch its head SHA and diff the files it shares with the reviewed PR:
siblings often fix the same bug differently, with different reason codes
or messages on the same lines, so the second merge conflicts and Bob must
choose one approach.  Compare the two fixes and recommend which parts of
each to keep.  Also check Bob's own open PRs, from gh pr list --author
@me --json number,files, for shared files, and report what the reviewed
PR duplicates of his and what each covers alone: a teammate may fix half
of a bug Bob is already fixing.  When Bob's PR has an approval whose
commit_id equals its current head and every reviewer comment is
answered, recommend merging it first and asking the teammate to rebase and
drop the duplicated part, rather than folding his change into theirs,
which discards a finished review.  Check both with gh api
.../pulls/N/reviews and .../comments before calling it ready: an
approval on an older head with unanswered threads is not ready.

Feedback on Bob's PRs: read inline comments with gh api
repos/OWNER/REPO/pulls/N/comments --paginate before planning fixes, merging
or reporting readiness, because gh pr view shows only review bodies and a
reviewer may add a second review minutes after the first.  An approval that
arrives with open critical comments on the same head is not merge-ready;
hold and report.  Before merging or reporting readiness, match every
top-level reviewer comment ID to a verdict and a reply: comments triaged
one inbox review at a time let a thread from another review go unread
until after approval.  Push fixes as a new commit rather than amending the
reviewed one, so reviewers can see what changed.  When the approval still
counts after the fix push, Bob does not want a re-review request: once
every comment is fixed and verified, rebase on main if he asks, rerun the
affected tests, push, reply on each thread with its fix and the commit,
and submit through merge-deploy.  Merge only when every comment is fixed;
hold and report any left open.  When a reviewer shows
that tests miss a mutation, apply each mutation to a copy, rerun the new
tests, and restore the file, so the fix is proven to catch it.  When a
fix replaces an implementation, such as reading data directly instead of
through a service, Bob wants this order: first show the new path gives
the old one's results on real local data, then make the change, then run
a short sanity test of the feature on the local stack, then reply on the
thread with that evidence; passing unit tests alone don't show the swap
preserved behavior.  Ask before replying on the comment threads.  When a
reviewer's fix adds handling for a failure path, such as a fallback,
deploy ordering or a longer timeout, measure how often that path runs in
prod (logs or read-only queries) before proposing it, and report the
count: Bob adds complexity only for paths that occur, and frequencies
change when the PR itself moves a threshold.  Likewise time a suggested
performance fix, such as caching a query, on the largest real local data
before adopting it, and drop it when the saving is negligible.  When a
reviewer's concern about load or size can't be measured before release,
such as repeated calls or large results in a new tool, Bob prefers to
ship with the existing cap, add log fields that measure it, and reply
that the fix follows if production data shows the problem.  Before
declining a suggestion because of another mechanism, check that the
mechanism runs in that case: a safeguard that triggers only past a
threshold does not answer a concern below it.  When
triaging review comments, give each one as the reviewer's point in plain
words, the concrete risk it addresses, then the verdict and why: Bob
asks for each of these when the reply gives only a verdict.

Review findings: present completed findings locally in Bob's Emacs with
PRESENT-REVIEW, using paths and line numbers from inspected source.  Pass
:SPEAK T only when Bob asks for narration.  Presenting never submits
anything to GitHub.

Inline reviews: call SUBMIT-INLINE-REVIEW to send line comments together
with an approved decision.  Publish only comments and a decision the user
authorized; approval does not merge the PR.  REVIEWED-COMMIT is the full SHA
actually reviewed.  Each comment is a plist (:path P :line N :body B
[:side \"LEFT\"|\"RIGHT\"]).  RIGHT, the default, uses new-file line
numbers and LEFT uses old-file line numbers, not diff positions.  Each
line must appear in the PR diff on that side; the helper refuses comments
outside it before posting anything.  If the head has changed, assess the
new commits before trying again; never replace the reviewed SHA just to
pass the check.  Never retry a submission after an error, timeout or
cancellation, because GitHub may have accepted it; inspect the PR's
reviews first.  When Bob says to approve a review report that has
findings, approve with each finding as an inline comment (severity,
problem, impact, suggested fix) on its anchored line, and put minor notes
that are not findings in the review body; a report without findings
gets a plain approval with no comments.  When Bob says he posted a
review himself or through another session, confirm it on GitHub with
gh api .../pulls/N/reviews, filtered to his login, before closing that
review's session and worktree: the review can land on a sibling PR or
not at all, so report the mismatch and keep the session until he
confirms.  Before reporting review status or posting a ready report,
compare each PR's live head with its reviewed SHA; when it moved, git
fetch origin pull/N/head, read git log OLD..NEW, and ask the existing
review session to re-review that range: a merge from main can resolve
or reopen an overlap finding, so the old verdict no longer applies.
When a review's session is gone, find its saved transcript with
(sessions:search-sessions \"pull/N\" :include-unregistered t) and hand
that session_file path to a new review session, asking it to recheck
each earlier finding at the live head rather than review from scratch.

Inbox: one poller in the shared kernel, started by the kernel init file,
reads GitHub every two minutes and records review requests (direct, or
for a team), assignments, and reviews on Bob's open PRs: approved,
changes-requested, commented, and pr-approved when the PR's review
decision becomes approved without a new approving review in the same
poll.  (inbox :limit 20 :kinds '(\"approved\")) returns saved events,
newest first; POLLER-STATUS shows the poller's health.  Never start a
second poller or poll in a loop; POLL-ONCE polls now.  *SUBSCRIPTIONS*,
set in the kernel init file, chooses which repositories and kinds the
inbox keeps.  The poller delivers new events to Mentat's Emacs inbox,
M-x mentat-inbox; *URGENT-KINDS* also play a sound there.  *EVENT-HOOKS*
holds functions the poller calls with each poll's new events, for
automations that react to them.  The inbox is read-only GitHub state, not
a request to act.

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
