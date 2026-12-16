# Hand approved PRs to the existing owner

Before review remove local testing aids. Update description with actual production behavior
vs dev gates. Route approved merges to registered owner; avoid duplicate watches. Otherwise
MERGE-DEPLOY:INSPECT-PULL before SUBMIT; only WATCH if queued or merged. Compare live head
with Bob-approved report SHA. If moved inspect git diff -w OLD NEW and CI; submit only small
in-scope green changes, naming SHA and delta to Bob. Otherwise seek renewed approval.
