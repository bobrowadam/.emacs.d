# Recover selected behavior from a superseded topic

Start a fresh worktree on the target. Inspect `git -C "$old" diff main...HEAD` (substitute the target), `git -C "$old" diff HEAD` and untracked files separately. Regression tests may be uncommitted.

Adapt the old test to today's API. Run against unchanged code and identify the first failing assertion. For races, block at the disputed boundary, trigger the competing event, release and check both recipients. Delivery to the new one doesn't exclude a stale write to the old one.

Cite evidence for behavior already covered. For each gap port only what makes the same test pass. Report each decision. Recovery doesn't authorize removing the source worktree.
