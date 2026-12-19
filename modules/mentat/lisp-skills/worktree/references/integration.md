# Transfer topic changes or retain a Mentat checkout

To move uncommitted work onto a teammate's branch, record its head, make a temporary WIP commit, then rebase onto origin/BRANCH. Check rebase status directly, never through tail. Resolve and continue before resetting to the recorded head to leave changes uncommitted. Check for conflict markers. For selected paths `git checkout OLD-SHA -- PATHS` stages files; stage later edits too and verify clean status.

Merge approved Mentat work from main or an unrelated Mentat worktree. Task sessions report the branch and commit to their parent orchestrator: the caller would block its own cleanup. From another project, use an authorized child there for the merge only. To retain this worktree, verify clean tested HEAD, create a unique unchecked-out branch there and pass that branch to mentat-checks:merge. Report the retained branch and session. Don't substitute this for requested cleanup.

Check :cleanup-job even on :merged. If present, verify the detached job's result instead of starting another cleanup. :incomplete at :cleanup means already merged. Verify clean and use FINISH, not forced removal.
