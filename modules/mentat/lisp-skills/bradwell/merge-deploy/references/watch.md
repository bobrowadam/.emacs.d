# Watching delivery and reporting

- WATCH follows queue rebuilds, then the merge SHA through Development
  and Production. It never dispatches, reruns, approves, cancels, rolls
  back or requeues.
- Review Dev's live trigger paths before passing EXPECT-DEPLOY NIL, and
  inspect workflow definitions if they changed.
- Production's run head can be newer than the deployed source, so WATCH
  verifies the compute-tag checkout and says so when logs cannot.
- To check whether an already merged commit is live without WATCH, read
  the latest SHA from gh api
  'repos/bradwell-ai/bradwell-monorepo/deployments?environment=production&per_page=1'
  and run git merge-base --is-ancestor COMMIT SHA. That SHA is the run
  head, so state the caveat above or confirm the compute-tag checkout.
- A green Slack notification job does not prove delivery. Send no test
  messages without approval.
- SERVICES are log service.name values such as golem-service; an unknown
  name counts zero. List them with
  (es:values-of "logs-*" "service.name" :since "6h" :n 40). Use the
  Elasticsearch skill to separate new startup or recurring failures from
  existing noise; report unavailable logs as an incomplete check.
- A failed Production run can deploy partially, and a later run can reuse
  its tag with another digest. If attribution is unclear, verify the live
  digest.
- Report queue/merge state, squash SHA, Development and Production
  results, run URLs, Slack outcome and runtime findings separately. Wait
  for MERGED before calling the PR ready for worktree cleanup.
