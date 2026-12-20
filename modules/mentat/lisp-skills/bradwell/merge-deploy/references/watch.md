# Watching delivery and reporting

- WATCH follows queue rebuilds, then the merge SHA through Development
  and Production. It never dispatches, reruns, approves, cancels, rolls
  back or requeues.
- A transient GitHub error ends WATCH with status github-unavailable; it
  does not retry. Check gh pr view PR --json state,headRefOid; if the PR
  is still open at the approved head, start a new WATCH and say so.
- Review Dev's live trigger paths before passing EXPECT-DEPLOY NIL.
- Production's run head can be newer than the deployed source, so WATCH
  verifies the compute-tag checkout and says so when logs cannot.
- Is a merged commit live? Take the SHA from gh api
  'repos/bradwell-ai/bradwell-monorepo/deployments?environment=production&per_page=1'
  and run git merge-base --is-ancestor COMMIT SHA; it is a run head.
- A green Slack job does not prove delivery. Send no test messages.
- SERVICES are log service.name values such as golem-service; an unknown
  name counts zero; list them with es:values-of. Separate new failures
  from existing noise; report unavailable logs as incomplete.
- A failed Production run can deploy partially, and a later run can reuse
  its tag with another digest; if unclear, verify the live digest.
- Report queue/merge state, squash SHA, Development and Production
  results, run URLs, Slack outcome and runtime findings separately. Wait
  for MERGED before calling the PR ready for worktree cleanup.
