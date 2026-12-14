For an approved Mentat merge, defer the operation itself:
`(start-job "Merge task" (lambda () (mentat-checks:merge branch)))`.
Passing the merge result instead runs the merge before START-JOB checks
its arguments. If the outer call fails, check `git merge-base --is-ancestor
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
with one line on what the work does. WORKTREE:FINISH :REMOTE :DELETE
removes a merged branch's GitHub copy once Bob approves deleting merged
branches. Before saying a session belongs to someone else, read its
current parent from SESSIONS:LIST-SESSIONS: Bob may have moved it.

When Bob asks to clean
finished sub-sessions, read (doc 'worktree) and call WORKTREE:CLEAN-CHILDREN
with your session ID and :SESSION-IDS listing the exact IDs of the finished
children Bob approved for cleanup. Do not omit the filter for finished-only
cleanup. Report what it kept and why. Do not treat completed work
as authorization to delete private notes or change task status.
