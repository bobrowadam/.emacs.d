# Resolve blocked or incomplete cleanup

Inspect worktrees, branches and sessions before retrying. FINISH can return a job waiting for sessions; pass :wait t to block and verify removal instead. Otherwise read job-result, including after the turn. Kernel restarts lose jobs. Verify removal; retry by directory if registration is gone. If FINISH says the session directory does not exist and neither `git worktree list` nor sessions:list-sessions shows the item, another session already cleaned it: report cleanup done, not an error. Ask Bob to leave displayed buffers. Clear mentat--prompt-draft only for an empty string; ask about real text.

For a detached PR re-review, refresh `git update-ref refs/mentat/review/N HEAD-SHA` only when clean and HEAD matches the current GitHub PR head. Retry FINISH.

Only if Bob explicitly approves discarding superseded unmerged commits that cleanup refuses: verify no registered session, record each short SHA, then `git worktree remove PATH` and `git branch -D BRANCH`. Force removal needs separate explicit dirt approval. Report SHAs for reflog recovery.

For selective CLEAN-CHILDREN, process finished grandchildren with their own parent first. Never cascade into an unselected descendant.
