# Close a task that others' work superseded

1. Map each fix in the issue to its state on `origin/main`: done, replaced by a named PR, or open. Grep main for the code each open fix targets. A replacing PR may not measure every scope the issue names; say which it covered.
2. Check `git status --short` and `git log origin/main..HEAD`. List unpushed commits and uncommitted edits. Flag unrelated edits, such as shared skill changes, separately.
3. Draft both texts in one reply for approval:
   - Linear comment: each fix's status with before/after numbers and the replacing PR, and where open items move.
   - Handoff to the receiving session: current state, each open item with its numbers and next measurement, risks to watch.
4. After approval, run LINEAR:ADD-COMMENT, LINEAR:SET-STATE to Done and SESSIONS:SEND with `:reply nil :status :done`. Re-read the issue's state.
5. Leave the worktree. Ask about each loose end: discard replaced code, or open a PR for unrelated edits. Then (doc 'worktree "cleanup").
