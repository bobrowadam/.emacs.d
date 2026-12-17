# Approving and submitting a PR

- Baseline to compare INSPECT-PULL's main rules against: squash, build
  concurrency 1, one entry per merge group, one approval. CI Status,
  Require Linear Issue and Integration Tests are required; preview
  publishing is optional and PR-only.
- When Bob accepts a bot review, run gh pr edit PR --add-reviewer
  tbradwell: a workflow approves when tbradwell is requested. "Merge if an
  agent reviewed it" counts once a review reports the current head clean:
  request tbradwell, wait for APPROVED, then SUBMIT.
- A child session can push after reporting, so compare the live head with
  the reported one before SUBMIT.
- Auto-merge enters the queue only after CI passes, so read the required
  checks before saying the PR is queued. After a rerun of failed jobs
  turns CI green, auto-merge can stay enabled with no queue entry: run
  gh pr merge PR --disable-auto, then SUBMIT again.
- If CI Status fails on code main changed since the branch was cut, merge
  origin/main, fix, run the failing check locally and push. Get approval
  for the new head, SUBMIT it and start a new WATCH; the old job stops
  with pr-head-changed.
