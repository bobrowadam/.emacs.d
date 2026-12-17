# Prepare the first push and link Linear issues

Before first push offer to “rebase and squash” unpushed work a later commit reverses. Only with approval:

1. Commit dirt as temporary WIP, never stash. Back up the tip on a branch.
2. Run `git rebase -i` with `GIT_SEQUENCE_EDITOR='cp TODO-FILE'`. Reorder picks to fix up reversed work into the surviving design. Resolve modify/delete with `git rm` only for final deletions.
3. Check `git diff --quiet BACKUP HEAD`. Amend messages to describe the result; fixups keep the first message. Report the backup; delete only after Bob accepts.

For an authorized PR read (doc 'github "pr-preparation"). Include issue IDs and URLs. Check the live Require Linear Issue workflow and obtain approval for extra comments. Avoid duplicates: `/linear` links any BRA ID in title or body, even closed, creating only if absent. Cite related PRs by number until then. Verify links and a passing check before readiness. Diagnose any failure.

For cleanup from the task itself have Bob run `M-x bob/mentat-kill-session-and-worktree`. With `C-u` it lists dirty files for explicit discard confirmation.
