# Rehearse rebases without touching the source checkouts

From the main checkout, choose a fresh scratch directory under `.worktrees/` and run `git clone --local --no-checkout . "$scratch"`. In that clone `origin` is the local source repository.

For each topic, run `git checkout --detach "origin/$topic"` then `git rebase origin/main` (substitute the intended target). A clean merge preview doesn't test individual commits. Record the first conflict and abort any stopped rebase before switching topics.

On success inspect `git diff --stat origin/main HEAD`. Test nonempty changes in the clone. Distinguish empty rebases, blocked checks and passing checks. Uncommitted source changes weren't tested. Remove only the disposable clone.
