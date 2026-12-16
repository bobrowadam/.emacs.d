# Verify merged branches before approved cleanup

After `git fetch --prune`, check ancestry against `origin/main`. For squash merges compare the tip with the merged PR's `headRefOid`. Skip branches checked out anywhere.

- Delete an origin branch only if its tip equals the merged head and no open PR uses it.
- Delete a local branch only if its tip is in `origin/main` or is an ancestor of the merged head. Divergence can mean unpreserved commits.

Standalone clones under `.worktrees/` have their own `.git` directory. Check each with `git status --porcelain` and `git log --branches --not --remotes` before offering removal.
