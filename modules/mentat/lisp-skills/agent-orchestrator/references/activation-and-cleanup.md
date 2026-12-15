Before merging a task branch, make sure its session owes nothing more:
the merge closes and unregisters it, so queued follow-ups, such as a
design revision Bob asked for, can no longer be sent or answered. Messages
to a busy child arrive and are answered in order. Match each reply's
"replies to your message" ID to the request it answers; a reply to an
earlier message does not mean later ones are done. Merge only after the
reply to the last outstanding request, and recheck the branch tip, which
the child may have rebased.

For an approved Mentat merge, defer the operation itself:
`(start-job "Merge task" (lambda () (mentat-checks:merge branch)))`.
Passing the merge result instead runs the merge before START-JOB checks
its arguments. Wait on the ID START-JOB returned, never a guessed next
number: sessions share the job counter, so a guess can wait on another
session's job. Bind it and wait in one form,
`(let ((j (start-job ...))) (list j (wait-job j :timeout 580)))`, not in
a separate call of the same parallel batch, where WAIT-JOB can run before
START-JOB registers the ID and fail with "No job". If the outer call
fails, check `git merge-base --is-ancestor
TIP main`, the activation result and cleanup before retrying: the branch
may already be merged and deleted.

After a failed activation, recheck live state before retrying or recommending
a restart, especially after a pause. Probe the changed API with a safe read:
a shared kernel may already have recovered. Verify the Pi command separately;
a working kernel function does not prove an existing Pi loaded its caller. Have the task
session validate recovery from that state, not only from a clean start.
Report what is merged separately from what is live. When Bob reports a
symptom again after a merged Pi extension fix, first check whether the
affected session's Pi restarted since the merge: an unreloaded Pi still
runs the old extension, so renew the pending reload request instead of
reopening the fix. After an approved
kernel restart and Pi reload, verify a new kernel process, the changed API
(including removal where intended), and that the expected Pi sessions are
attached with no reloads pending. A reload notice in one conversation proves
only that conversation reloaded. Check whether failed activation skipped
worktree cleanup and report that separately.

A merged Elisp change counts as live only when Bob's Emacs has its new
definition: probe a symbol the commit added with EMACS-EVAL (FBOUNDP,
BOUNDP), not SYMBOL-FILE, which names the old file too. A changed DEFFACE
is not refreshed by a module reload, and theme entries can still override
it: apply the new spec with SET-FACE-ATTRIBUTE, clearing attributes the
theme set, and report that a fresh start also picks it up. Likewise, a
reload does not undo an ADD-HOOK or ADVICE-ADD that the commit deleted:
grep the diff for removed ones, then check and remove each from the live
hook or function with EMACS-EVAL, since the stale function still runs
and can override the new behavior. A change applied only when an object is
created, such as a buffer name or a buffer-local setting, leaves existing
buffers in the old state: apply it to them with EMACS-EVAL after the merge
and report that, or Bob sees no effect until his sessions restart.
The same probe applies to a change in Bob's config module
`~/.emacs.d/modules/mentat/bob-mentat.el`: `(bob/compile-and-load-init-file)`
does not reload it once `use-package` has loaded it, so after Bob reports
a config reload, check a changed value with EMACS-EVAL and, if stale,
`(load "~/.emacs.d/modules/mentat/bob-mentat.el" nil t)`.

When a task's final reply is only a short note, its full report is in an
earlier reply: read the transcript's assistant texts before verifying or
merging, because LATEST-REPLY returns only the last one.

Before cleaning up a session whose feature runs as a background service
(a kernel thread, an Emacs mode or hook), confirm it is actually running:
its kernel package is loaded with a live thread and the Emacs side is
armed. Merged code with nothing that starts it is not done; send the task
session back to add startup and verify it, and keep the session until then.

Before cleanup, inspect merge state, local changes, private notes, and session
activity. Preserve uncommitted work and transcripts. After a Mentat merge,
check the finished task ID in SESSIONS:LIST-CHILDREN and the checkout in
`git worktree list`. If cleanup was blocked, check for unfinished descendants,
then call (worktree:finish directory :remote :keep) on the clean merged
checkout, or pass the remaining session ID if the checkout is gone. A busy
or displayed session can defer cleanup. Follow the returned job, then recheck
both inventories and `git branch --list BRANCH`. If the job ID is unknown
after a kernel restart, go straight to those checks: a missing job says
nothing about what was removed. Retry FINISH only for a remaining eligible
checkout or session. Never force closure or move Bob's windows.
If the blocker persists, tell Bob exactly what needs his intervention.

When proposing worktree cleanup, classify every leftover worktree before
reporting it; never list one as unclear. Compare against the local main
line (`main`, or the repo's trunk such as `bob`), not origin/main: Bob often
leaves origin far behind, so origin/main misreports landed work as unmerged.
For each, run `git cherry main BRANCH` for unlanded commits, `git ls-remote
--heads origin BRANCH` for a backup, and `git grep` a distinctive symbol
from its uncommitted diff against main. Report it as stale (everything is
on main), parked (pushed but unmerged), or local-only (lost on removal),
with one line on what the work does. Leave work that is still active, such
as an In Progress issue or a session mid-task, out of every deletion
choice, including "delete all", even when its commits are local-only: an
offer to delete it reads as a plan to throw away live work. Name it once as
kept and why. In repos that squash-merge, `git cherry` and ancestry miss
landed work: compare the branch tip with the merged PR's headRefOid
(`gh pr list --head BRANCH --state merged --json headRefOid`), and treat a
tip contained in that head as merged. WORKTREE:FINISH :REMOTE :DELETE
removes a merged branch's GitHub copy once Bob approves deleting merged
branches. Before saying a session belongs to someone else, read its
current parent from SESSIONS:LIST-SESSIONS: Bob may have moved it.

When Bob asks to clean
finished sub-sessions, read (doc 'worktree) and call WORKTREE:CLEAN-CHILDREN
with your session ID and :SESSION-IDS listing the exact IDs of the finished
children Bob approved for cleanup. Do not omit the filter for finished-only
cleanup. Report what it kept and why. Do not treat completed work
as authorization to delete private notes or change task status.
