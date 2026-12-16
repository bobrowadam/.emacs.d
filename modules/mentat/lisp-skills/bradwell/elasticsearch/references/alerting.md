# Kibana alerting at Bradwell

Verify these notes against live rules; they change.

## Rules

- Generic Error Query Dev (6f9ee2aa-bb96-47b5-ae2c-cd8f2ba0fa66) is a KQL
  rule; Generic Error Query Prod (cd57ea30-78e5-4653-8b74-6b5f6ba55de6) is a
  Query DSL rule over logs-*. Both are .es-query rules. The prod rule is
  disabled; PostHog error tracking replaced it. Their query is similar to
  `attributes.error.id : * or ((severity_text : "ERROR" or severity_text : "FATAL") and not body.text : "Exception in ASGI application")`.
- EKS Deployment Unavailable, EKS Node Memory Pressure and EKS Node Not
  Ready exist for Dev and Prod; the first uses
  metrics.k8s.deployment.available : 0 with namespace exclusions. The
  Prod Node Not Ready and Deployment Unavailable rules fire on more than
  2 matching one-minute samples in 5 minutes, so node rolls and pod moves
  don't alert.
- Pod hanging requests - Prod (b0dd3aa1…) counts server spans over 30 s
  per pod and fires only when they span at least 3 distinct routes, since
  a hung pod slows every route and one slow route is a flow bug or
  slow by design. In a 7-day backtest, the one real hang (files-service
  4wbjg, 2026-12-03) had 5–12 slow routes; false positives had 1–2.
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
- Prod rules that need on-call action post to Slack Production Alerts:
  the EKS rules, Deployment crash looping, the LLM rate rules, Claude
  prompt cache regression and High Claude token volume.

## Connectors

- Slack Production Alerts e1e4fdc3-fbf9-4995-9f3f-75752beeabca posts to
  #production-alerts, the single on-call channel.
- Slack Dev 5597d4ac-0039-44a6-ae45-f617cfffdf23, Slack Prod
  6a4fb215-a08f-45bf-8bce-8a626be69a2d (#elastic-alerts-prod, deprecated;
  don't route rules to it). All are incoming webhooks of the Elastic
  Slack app.
- Linear - Create Elastic Error Issue 92c1a4a1-530b-4960-a4a3-c26fd3b8eb5e,
  a webhook to https://api.linear.app/graphql used by the prod rules.
- PostHog Capture - Prod a4b0aa6a-d365-46fa-b4c0-86aebf4f6f33, a webhook
  to https://us.i.posthog.com/i/v0/e/. Bob wants findings that need triage
  but not on-call action now, such as one regressed route, to land in
  PostHog error tracking, not in Slack: the action body sends a
  `$exception` event with its own exception type and
  `$exception_fingerprint` set to the grouping key, so each key becomes
  one issue, plus `$process_person_profile: false` for the synthetic
  distinct_id. PostHog then posts each new issue to #posthog-errors.
  This is the route for a backend warning whose rate signals a fault:
  keep the log at `warn` and add a rule over its share of attempts,
  rather than raising the log to `error` or posting to Slack.
  Slow model regression - Prod (10605541-3504-41f3-9df6-586b96ee0639)
  uses it and is the action body to copy: it sends a `SlowModel`
  exception with `$issue_name`, `$issue_description` and the measured
  values as properties. Slow route regression - Prod
  (0e319b8e-17cc-4c29-8c02-236a31d52d91) sends `SlowRoute` per route whose
  last-hour p95 is at least 3× and 2 s above its own 7-day p95
  (`STATS ... WHERE recent` / `WHERE NOT recent` splits one query into
  recent and baseline). Check each rule's enabled state before relying
  on it.
- RULE and RULE-STATUS need the full rule ID; a prefix returns 404. Use
  FIND-RULES by name to get it.
- Rules share connectors: match a notification to its rule by the action
  template, not the rule name.

## Editing

- Change queries, params and Slack text only with `es:update-rule`,
  passing the live value as EXPECTED.
- To cut a rule's false positives, make the condition match the failure
  the rule names rather than excluding the routes or values that fired:
  a pod-health rule should require a pod-wide signal, such as slow
  requests across several distinct routes (`COUNT_DISTINCT` of a
  `CASE(..., name, null)`), because one slow route is a flow bug or slow
  by design and exclusion lists go stale. Backtest before proposing: run
  the rule's STATS `BY w = BUCKET(@timestamp, <window>)` and the group
  over 7 days, then summarize per group, so each known real incident
  and each false positive shows which side of the threshold it falls on.
  Run the final query on one real-incident window and one
  false-positive window just before writing it.
- Slack text is in actions[].params.message. A Linear action's
  params.body is a JSON string holding the GraphQL payload: parse it, edit
  variables.input.title or description, and serialize it again.
- Error templates list attributes.email, email, then attributes.user_id,
  attributes.userId and attributes.user.id, and optional attributes.context,
  before the error message.
- Exclude namespaces with
  `NOT resource.attributes.k8s.namespace.name : (kube-system OR preview-*)`.
- Dashboards with timeRestore save the time picker's range as their
  default: set it before saving and check timeFrom and timeTo afterwards.
