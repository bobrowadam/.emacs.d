# Resolve pushed-branch conflicts and compare patches

Check baseRefName, fetch and preview git merge-tree --write-tree --name-only HEAD
origin/BASE. Exit 1: git show TREE:PATH (first line tree). If stack already contains base
work under other SHAs propose retargeting to main. On pushed PRs merge actual base rather
than rebase even if repo prefers rebase. Rewrites require Bob's force-push approval and
--force-with-lease=BRANCH:OLD-SHA. Rerun new tests before pushing.

Verify parents PR then main. Compare git patch-id --stable first fields for git diff
M^2...M^1 and git diff M^2 M. Repeat -U0 for context differences. Always inspect git show
--remerge-diff M and overlapping hunks for placement and whitespace.

Compare `git diff --stat M^2 M` to the intended PR after committing: hooks can
reformat unrelated incoming files. For an unpushed merge with only that noise,
restore those paths from M^2 in index and worktree, amend, and verify again.
If Lefthook reapplies the formatting, exclude just that formatter for the
restore-only amend. Run Biome on the actual PR diff against M^2. If Mentat
also checks incoming files, verify failures on unchanged base files separately
and report them instead of widening the PR.
