# Alert runbooks

- Pod hanging requests - Prod (b0dd3aa1…) counts server spans over 30 s
  per pod and fires only when they span at least 3 distinct routes, since
  a hung pod slows every route and one slow route is a flow bug or
  slow by design; a backtested real hang had 5–12 slow routes.
  Before deleting the pod it names, group its slow spans by
  `name`: if they are all one slow-by-design route, such as
  `POST /api/files/upload-batches/:batchId/files`, it is a false positive.
  files-service logs `Upload request slow` with `attributes.phase`;
  `receiving_body` is the client's upload bandwidth, and deleting the pod
  would kill the user's in-flight uploads.
- Deployment crash looping - Prod counts a deployment's restarts over 15
  minutes. First check for a Production deploy in progress: `kubectl get
  rs,pods` shows whether the crashing pod belongs to the new ReplicaSet
  and whether the old pod is still Ready. A rolling update keeps the old
  pod serving until the new one is Ready, so a new pod failing at startup
  drops no traffic; read its termination log for the cause and follow the
  rollout rather than rolling back. Once the alert clears, read the run's
  job conclusions: a failed run can deploy services but not later jobs
  such as deploy-client, and a Terraform registry timeout there is
  transient, so offer Bob `gh run rerun ID --failed`.
- PostHog "New issue" for a backend error: run TRIAGE or an ERROR
  query over the minutes around the Slack time; backend issues come from
  error logs, so a HogQL $exception search by type often finds nothing.
  A TypeORM QueryFailedError keeps the key in attributes.err.driverError
  .detail and IDs in attributes.err.parameters; regex the IDs out, then
  read the request's other logs, such as the Stripe event type.
- ModelRateLimited: group research-service llm_provider_attempt_failed by
  attributes.kind and user, then check llm_call_timing and
  background_memory_failed to tell chat impact from background work.
