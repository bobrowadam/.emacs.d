# Watch the pushed SHA and diagnose CI failures

After push finishes read git rev-parse HEAD and PR mergeable. Resolve conflicts first (no
merge ref means no runs). WATCH-CHECKS on that SHA, timeout 1800. Never WAIT-JOB or poll
JOB-RESULT, even for CI requests. Report gh pr checks now including pending; watch reports
later. Cancel by returned ID. After restart use live checks.

Compare headRefOid/statusCheckRollup with watched SHA. Report current first, stale
separately. Check run conclusion/headSha for unexpanded matrix names (often cancelled). Never
assume another run passed. Use gh run view --job ID --log-failed; read assertions or stderr
before error after stripping ANSI. While other jobs in the run are still going, logs are
unavailable (empty API body), so read the failed job's annotations at once with gh api
repos/O/R/check-runs/JOB_ID/annotations; their path may be .github, so map each message to
the diff by line number. Docker Hub 429 is registry pressure, also affects queue.
Only rerun completed failed jobs with approval. See ci-evidence for coverage.
