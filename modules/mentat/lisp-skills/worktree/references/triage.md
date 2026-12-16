# Audit old worktrees without changing them

Match `git worktree list` to `(sessions:list-sessions :directory dir)` per checkout. No sessions doesn't mean finished. Record `git status --porcelain`, `git log --oneline main..HEAD` and `git diff --stat main...HEAD` separately. Substitute the intended target for `main`. Only status includes uncommitted work.

Check behavior against current code and tests. For modified or untracked files run from the root:

    git log --find-object="$(git hash-object -- "$file")" main -- "$file"

A hit can mean addition or removal. Verify current content; inspect deletions and unmatched diffs separately. Another local topic containing the commits doesn't satisfy CLEAN's preservation check.

See references/rehearsal.md for rebase trials and references/recovery.md for selective ports. For merged branches see references/sweep.md. Recommendations aren't approval. After authorized cleanup recheck worktrees, branches and session IDs. Reflog merges prove integration, not cleanup.
