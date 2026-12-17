# Prepare a PR and verify issue links and reviewers

Follow writing: one short paragraph on outcome, problem, issue link and essential scope.
Rewrite, don't append lists or tests. Include extracted binary changes. Verify
origin/BASE...HEAD paths and latest decisions, not titles. Use --body-file. Remove hand-test
aids via branch history; wait for final CI before ready. Preview label deploys.

Bradwell Require Linear Issue needs a comment with linear.app/.../issue/ URL. Check body,
integration comment and checks before proposing another. Moving? Change title ID and body
URL; recheck after ~20s. Report retained branch issue; don't rename unasked.

Unspecified reviewer: git log -L then recent authors, confirm login via PR author search,
never Bob. Weigh only authors active in the repo in the last ~month (git log --since on
the area and the service) — file history names people who have left. Explain choice. Bradwell teamgist/auto approval = tbradwell, not human review.
Replacing reviewer leaves CHANGES_REQUESTED; obtain dismissal approval and recheck
reviewDecision.
