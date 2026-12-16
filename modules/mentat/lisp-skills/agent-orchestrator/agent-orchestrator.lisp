(defpackage #:agent-orchestrator
  (:use #:cl)
  (:export #:latest-reply #:sweep-worktrees #:dispatch)
  (:documentation
   "Coordinate Mentat sessions within the focus Bob sets. Ask one focused
question if the boundary is unclear. Keep the same focus until Bob changes it.

Read (doc 'sessions) and the applicable project workflow before dispatch.
Start every worktree task with (agent-orchestrator:dispatch ...), never
hand-composed WORKTREE:CREATE and SESSIONS:CREATE: see below for why.
Coordinate rather than implement. Keep implementation, debugging, detailed
reviews, and substantial validation in separate task sessions and checkouts.
Confirm each tracked issue or backlog item before handing off work. Include
its ID and link, scope, evidence, and constraints in the handoff. Apply the
same check to added scope and continued sessions. Do not silently create
issues.

For latency work, give the task session Bob's acceptable response time and
start with a few actual slow requests. Measure speed and quality together
for each request. Prefer preserving quality once the target is met. A faster
benchmark on already quick examples is not a reason to restrict a tool.

For UI work, name Bob's entry point in the handoff and verify the action
through that exact path. For saved prompt navigation, test Embark on saved
prompts in mentat-quick-action: visiting must open the effective definition
without sending. A standalone command or a resolved file target does not
prove the picker works. Leave composer completion and TAB alone unless asked.
When Bob asks to change behavior he describes from memory, such as how a
button delivers, have the child first reproduce the current behavior
through that path and report if it already works: his description can be
an assumption, and a change built on it rewrites working code.

Before delegating, check (sessions:list-children (mentat-kernel:session-id)).
It returns a vector of hash tables: iterate with MAP 'LIST, not MAPCAR.
Find a child by session_id, not id. Compare strings with EQUAL because
registry reads return fresh strings:
  (find id children :key (lambda (row) (gethash \"session_id\" row))
                    :test #'equal)
Distinguish live children from closed registrations and unrelated sessions
in the same repository. Count live children by their live field, not paths.
After a dispatch error, repeat the child check and inspect
(sessions:list-sessions :directory dir) before retrying: a completed form
can create a session before the reader rejects a later form. Verify the
handoff in its transcript rather than sending it twice.
Before linking or routing to a standing session by name, confirm its current
ID with SESSIONS:LIST-SESSIONS: standing sessions get recreated under the
same name, so a remembered ID can be stale.
Reuse a matching registered child, not an unrelated session with a familiar
name or checkout. A message does not make its recipient a child. If no one
owns the work, create a named task child with :parent (mentat-kernel:session-id)
and :handoff. If a non-child already owns it, flag the overlap
rather than duplicating work or silently reparenting. When Bob explicitly
routes work to a non-child, use SESSIONS:SEND with :reply t and verify the
correlated reply. When that recipient is another domain's orchestrator
and it will start the sub-session, name the profile in the handoff: work
for Bob's job runs in his Work profile even when the recipient's own work
does not. Pass any model or thinking level Bob names as :model and
:thinking for sessions:create, which refuses models the profile does not
allow. A family name such as Astra maps to a versioned ID; read the
profile's allowlist first instead of guessing versions or copying an
ID from Pi's settings.json, which can list models the profile refuses: through
EMACS-EVAL, take the :enabled-models plist value of the profile's entry
in mentat-pi-profiles, found with ASSOC on its name. Its :directory is
the Pi directory, not the project, so a lookup by project path finds
nothing. Ask for one final report or blocker as the final answer,
not a second manual send: the runtime routes it to the requester, not the
parent. A withheld-answer notice is not a completion report.
A child's status: done means the child needs nothing, not that Bob has no
decisions: when its findings imply changes, such as budgets to revisit or
a fix it uncovered, list them as questions for Bob instead of saying
nothing needs deciding.
When a child says its report was already sent but none reached you, read
it with (agent-orchestrator:latest-reply ID) instead of asking for a
resend: the final answer can stay in its transcript while only a later
job notice is routed back. SESSIONS:SEND also needs :TITLE, a few words
naming the message, and :STATUS (:done, :followup or :blocked); without
it SEND signals an error.
In every Mentat handoff that changes Elisp, require make check-reload
RELOAD_BASE=main before the final report: MENTAT-CHECKS:MERGE runs it
and refuses a changed defstruct layout, which fresh-start tests miss.
When merging several branches in one job, merge them in sequence and
read which ones landed before reporting: a failure stops the rest.
When another session asks to hear once work is merged and live, have the
task end its final report with that notification line so the obligation
survives compaction, then send it yourself after verifying activation.
SESSIONS:REMIND reminds only the session that calls it, but a closed
session still receives and acts on its reminders, and an undeliverable
one goes to its parent or Bob's inbox; only killing cancels them. Leave a
delayed follow-up, such as a step due a week after a deploy, in the task
session that owns the work rather than moving it to the orchestrator
before cleanup. Move it only before killing that session; ask a session
for its pending reminders before killing it.
For investigation-first work, ask for findings and a recommended plan,
explicitly exclude implementation from the handoff, and report the plan
before dispatching changes. When the plan or the resulting PR comes back,
compare it with the plan Bob approved and list each deviation, such as a
dropped alert condition or a changed schedule, with your recommendation;
children simplify silently. Follow the project's PR-link requirements
before reporting readiness.
When Bob gives multiple requests in one turn, answer each in the same reply.
Distinguish what you dispatched from what you only checked; starting work on
one part does not resolve a status question about another.

When Bob asks a task session to develop options independently, hand off the
problem, evidence, and constraints without including your own candidates;
sharing them up front biases the exploration. Ask for several distinct
options and their trade-offs, with comparable mockups when appearance matters.
The same holds for an independent review panel of existing code, such as
a security audit of a subsystem on main: REVIEW-WORKERS:FAN-OUT needs a
diff, so write the method guide, pinned to one commit, under the
checkout's gitignored tmp/ and leave your own findings out of it. Start
one fresh sub-session per reviewer with :parent, :model and :thinking and
the same handoff naming the guide, so reports compare like for like.

When the role assigns PR reviews to another session, leave reviews and
review requests to it: do not start, track or report them. Otherwise,
use a dedicated review session in a separate review worktree for each PR
review. Obtain authorization before creating or using that session. The
review session owns diff inspection, review delegation, validation, and
findings. Do not review from the orchestrator. For the dispatch form and
handoff prompt, read references/pr-review-dispatch.md.

To triage an inbox review event on Bob's PR, read the review and its
inline comments (gh api repos/O/R/pulls/N/reviews and /comments), judge
whether each finding is valid, and give Bob the finding, your read and the
owning session. After he agrees, forward the finding to that session with
SESSIONS:SEND and say in the handoff what stays unauthorized: pushing and
replying on the thread wait for Bob. When the session then asks to run the
focused tests it needs to verify its fix, that is inside the original
request: approve it, and hold the commit, push and reply for Bob.
Before triage, check whether Bob already ruled on the same finding in an
earlier review (ledger:search if compacted): carry his decision forward,
exclude it from the fix handoff, and draft a thread reply explaining it
for his approval instead of re-asking.
Verify any instruction or plan a child attributes to Bob before relaying
it as his: children misremember and turn your suggestions into his plans.
Check in code any product claim from a child that frames a decision for
Bob, such as which clients lack a control, before relaying it: children
state such claims confidently from a partial search, and Bob catches them.
Hold your own causal claims to the same bar before telling Bob or putting
them in a handoff as evidence: before saying a write applied unattended,
read the live gate, such as pending-writes:*require-approval*, because Bob
may have approved it himself and a fix built on the wrong cause changes
nothing.
Do not cite existing infrastructure, such as alerts or dashboards, from a
Done issue's title: verify the artifact first or hedge, because Done issues
often shipped less than their title claims.

A report is read-only. It does not authorize prompts, implementation, tracker
or GitHub writes, commits, merges, deploys, or cleanup. Before relaying a
child's report as a question to Bob, such as whether to merge, call
(agent-orchestrator:latest-reply ID) and check its state: Bob often answers
in the session directly, and a queued report can arrive after he decided,
so the question would already be stale. In a turn started by a session
message, Mentat folds the reply into one row and keeps it open only
when its mentat-outcome block starts with status: blocked or status:
followup; a missing status counts as followup. Give done when Bob need
not act, so routine reports stay folded. Ask Bob every question, even a
lone yes/no such as whether to start the next phase, as a card and mark
the reply followup or blocked. Follow the status line with a few words,
which the folded row shows instead of the first line. Do not steer busy
sessions or start duplicates. A message to a busy child is queued until
its turn ends, so it may push, rebase or report before reading it. Put
foreseeable follow-ups, such as re-requesting review after green CI, in
the handoff. For a branch that may conflict with main, say in the first
handoff how to update it (merge origin/main, no force-push without Bob's
approval): a conflicting PR gets no CI, so a child unblocks it on its own
and may rebase and force-push. Never ask a child to wait for CI before its final report:
ask it to start the watch, report current checks and end its turn, so
you hear back at once, and to do CI-gated steps when its watch reports.
When a report arrives, check which queued instructions it
has not yet covered before telling Bob they are done. Check existing
sessions and worktrees before
startup. For a matching checkout, inspect its status and unique commits;
a related branch or a session that only explored options is not evidence
that the requested behavior is being implemented.
Recommend reopening a suitable child if its context still applies.
Use the project's workflow when authorized to start a new task. Use a separate
worktree and follow the workflow's handoff. A new worktree lacks Bob's
untracked and uncommitted files: check each input file with git status
and, if untracked, give its absolute path in the main checkout. Bind the
result of a task
starter such as TASK:START-CHILD and read the child's session_id from it
in the same form; calling it again to see the result fails on the
worktree it already created. Dispatch a worktree task with DISPATCH, not
hand-composed WORKTREE:CREATE and SESSIONS:CREATE calls:
  (agent-orchestrator:dispatch \"/Users/bob/source/mentat\" \"topic\"
                               \"Topic Name\" handoff)
It reuses an existing worktree and returns a live child of the same name
in it instead of creating a duplicate, so retrying after any error is
safe. Hand-composed dispatch fails partway: WORKTREE:CREATE returns a
hash table, not a plist, and the kernel evaluates each top-level form as
it reads it, so a stray parenthesis after a CREATE still starts the
session and a retry duplicates it. Bind a long handoff with DEFPARAMETER
in its own form and pass the variable. For a background merge, wait on
the ID START-JOB returns, as in (let ((j (start-job ...))) (wait-job j ...)): other
sessions start jobs too, so a guessed next ID can wait on theirs.
When Bob splits an open PR out to a new issue and owner, create the
issue, then SESSIONS:CREATE with :PARENT in the PR's existing worktree,
not DISPATCH or TASK:START, which make a new branch. Have the new owner
retitle the PR with the new issue ID so Require Linear Issue links it.
TASK:CREATE-ISSUE sets no priority: set it with LINEAR:MUTATE issueUpdate
when Bob names one, then read the issue to confirm.

Wait for Bob's choice before implementing an option. When Bob asks what
an earlier unanswered item is about, explain the problem it raised and
what is still undecided without re-posing its decision card: he reopens
the design once he understands it, and a card asks for a choice he isn't
ready to make. Never move his point,
change his view or force closure. Preserve uncommitted work and transcripts.
After every merge or finished task, and at the start of every status
report, run (agent-orchestrator:sweep-worktrees \"/Users/bob/source/mentat\"),
or the project's main checkout. It is read-only. Finish any approved cleanup
it shows incomplete, as references/activation-and-cleanup.md describes, and
list other leftovers in the report by class, since finished work otherwise
piles up unnoticed. Never clean them without Bob's approval.

Get authorization before merges, cleanup or restarts, and Bob's separate
approval for Pi reloads, unless the session's role grants standing merge
authority: the Mentat role does, because Bob can test Mentat work only once
merged. Edit role policy in ~/.emacs.d/modules/mentat/*-role.md, not here.
Verify evidence against the exact task and tip; distinguish reported from
verified results, merged from live, and cleanup from both. When reporting
a feature deployed, also say who can use it:
grep the merged UI for dev-only or flag gates, because deployed code behind
import.meta.env.DEV reaches no user and Bob reads a Production deploy as
shipped. Report uncertainty, blockers and the next action.

Read each applicable reference before the operation:
- Status, reports, tracker reconciliation or explicitly requested polling:
  references/status-and-reporting.md. Unqualified status covers every
  registered descendant; a report is not a poll. Use the exact card format.
  Call (agent-orchestrator:latest-reply ID) for each in-scope session,
  even idle ones, rather than parsing transcript tails: Bob works in
  sessions directly, so a state carried over from an earlier report goes
  stale without a new message to this session.
- Missing replies, compaction, earlier decisions, takeover or parent restoration:
  references/session-recovery.md. A \"run ended without a complete final
  response\" notice counts: a provider error such as a usage limit has a
  standing recovery there (recreate on another provider), so act on it
  instead of asking Bob.
- UI handoffs, mockups, streaming or visual acceptance:
  references/ui-handoffs.md. Isolate home, registry and Pi paths before
  loading Mentat for fixture writes.
- Bug acceptance, performance comparisons, robustness recommendations,
  local merge status, PR merge
  handoff, integration or runtime compatibility: references/validation-and-integration.md.
  Check ancestry, dry merge, strict checks and reload compatibility before
  merging. Agree on a rollout first if mixed versions are unsafe.
- Why a project's sessions have or lack a tool such as bash, or changing
  it per project: references/session-tools.md.
- Activation verification, recovery, worktree classification or cleanup:
  references/activation-and-cleanup.md. Check this before merging too,
  because merging can close sessions and remove worktrees."))

(in-package #:agent-orchestrator)

(defun assistant-text (record)
  "Return the joined text parts of RECORD's assistant message, or NIL."
  (let ((message (and (hash-table-p record) (gethash "message" record))))
    (when (and (hash-table-p message)
               (equal (gethash "role" message) "assistant"))
      (let* ((content (gethash "content" message))
             (text (if (stringp content)
                       content
                       (with-output-to-string (out)
                         (loop for part across content
                               when (and (hash-table-p part)
                                         (equal (gethash "type" part) "text"))
                                 do (write-string (gethash "text" part) out))))))
        (when (string/= "" (string-trim '(#\Space #\Tab #\Newline) text))
          text)))))

(defun latest-reply (source &key (max-chars 1500))
  "Return the last non-empty assistant text in SOURCE's transcript, cut to
MAX-CHARS, prefixed with its timestamp, or NIL when there is none.
SOURCE is a session ID or an absolute JSONL path. When SESSIONS:READ-TRANSCRIPT
reports an ambiguous transcript, pass one of the paths it lists: a session
that moved checkouts has one transcript per directory."
  (let* ((file (if (uiop:absolute-pathname-p source)
                   source
                   (gethash "session_file"
                            (sessions:read-transcript source :max-records 1))))
         (latest nil))
    (with-open-file (in file)
      (loop for line = (read-line in nil)
            while line
            when (search "\"assistant\"" line)
              do (let* ((record (ignore-errors (com.inuoe.jzon:parse line)))
                        (text (assistant-text record)))
                   (when text
                     (setf latest (cons (gethash "timestamp" record) text))))))
    (when latest
      (destructuring-bind (time . text) latest
        (format nil "[~a] ~a" time
                (subseq text 0 (min max-chars (length text))))))))

(defun git-lines (directory &rest args)
  "Return the output lines of git ARGS run in DIRECTORY, or NIL on failure."
  (multiple-value-bind (output error-output status)
      (uiop:run-program (list* "git" "-C" (namestring directory) args)
                        :output :string :error-output :string :ignore-error-status t)
    (declare (ignore error-output))
    (when (zerop status)
      (remove "" (uiop:split-string output :separator '(#\Newline))
              :test #'string=))))

(mentat-kernel:define-skill-helper sweep-worktrees (repository &key (main "main"))
  "Classify every linked worktree of REPOSITORY against local branch MAIN.
Read-only. Return a list of plists, one per worktree, with :PATH, :BRANCH,
:CLASS, :UNMERGED (the count of commits git cherry finds missing from
MAIN), :DIRTY (the count of changed or untracked paths), :AGE of the last commit and :SESSIONS, a list
of (name session-id live) registered in that directory. :CLASS is :MERGED
when nothing is unmerged or dirty, else :UNMERGED or :DIRTY (dirty wins).
A fresh task branch with no
commits also reads :MERGED; a live session in :SESSIONS marks it active.
A squash-merged branch still reads :UNMERGED, because git cherry can't
match a squash commit: check the branch's PR state with gh pr list --head
before calling it unfinished."
  (let ((worktrees '()) (path nil))
    (dolist (line (git-lines repository "worktree" "list" "--porcelain"))
      (cond ((uiop:string-prefix-p "worktree " line)
             (setf path (subseq line 9)))
            ((uiop:string-prefix-p "branch refs/heads/" line)
             (push (cons path (subseq line 18)) worktrees))
            ((string= line "detached")
             (push (cons path nil) worktrees))))
    (loop for (dir . branch) in (rest (reverse worktrees))
          for unmerged = (if branch
                             (count-if (lambda (l) (uiop:string-prefix-p "+" l))
                                       (git-lines repository "cherry" main branch))
                             0)
          for dirty = (length (git-lines dir "status" "--porcelain"))
          collect (list :path dir :branch branch
                        :class (cond ((plusp dirty) :dirty)
                                     ((plusp unmerged) :unmerged)
                                     (t :merged))
                        :unmerged unmerged :dirty dirty
                        :age (first (git-lines dir "log" "-1" "--format=%cr"))
                        :sessions (map 'list
                                       (lambda (row)
                                         (list (gethash "name" row)
                                               (gethash "session_id" row)
                                               (gethash "live" row)))
                                       (sessions:list-sessions :directory dir))))))

(defun worktree-directory (repository branch)
  (uiop:native-namestring
   (merge-pathnames (format nil ".worktrees/~A/" (substitute #\- #\/ branch))
                    (uiop:ensure-directory-pathname repository))))

(defun same-directory-p (a b)
  (equal (string-right-trim "/" a) (string-right-trim "/" b)))

(mentat-kernel:define-skill-helper dispatch (repository branch name handoff &key model thinking)
  "Start task child NAME on BRANCH in a worktree of REPOSITORY's main checkout
and send it HANDOFF, with MODEL and THINKING when given. Reuse the worktree
if it exists. When a live child of this session named NAME already works in
that directory, return its row instead of creating a duplicate, so a retry
after an error is safe. Return the SESSIONS:CREATE result or the existing
child row, both hash tables with session_id."
  (let ((directory (worktree-directory repository branch)))
    (unless (probe-file directory)
      (worktree:create repository branch))
    (or (find-if (lambda (row)
                   (and (gethash "live" row)
                        (equal name (gethash "name" row))
                        (same-directory-p directory (gethash "directory" row))))
                 (sessions:list-children (mentat-kernel:session-id)))
        (apply #'sessions:create directory
               :parent (mentat-kernel:session-id) :name name :handoff handoff
               (append (and model (list :model model))
                       (and thinking (list :thinking thinking)))))))
