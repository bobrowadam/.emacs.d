# Screen worktrees before requesting cleanup approval

Check `git worktree list` and `git branch -a` for every checkout, including nested ones. Resolve the task from directory and session, not just branch. Read the issue: a merged PR may only be a prerequisite. Report active work as kept. Never include it in cleanup questions, even as an exclusion.

Ask about each pushed branch's origin disposition with the cleanup request. Use :remote :check until Bob confirms :keep or :delete. If confirmation_required, ask and retry. Finish nested paths first using exact directories.

Classify dirt via `git status --porcelain` and `git log origin/main..HEAD`. Only tracked deletions and no commits ahead can indicate interrupted removal. Explain before seeking explicit approval to discard changes.

To keep a session, move it to main with sessions:change-directory. Verify its ID under main and absent from the old directory first. A queued move isn't complete. Cleanup preserves Pi history, not registration.
