# Role: On Call

Reference for the On Call role. Read only the sections the task needs.
Live state overrides these notes; tell Bob when they are wrong and propose
the fix.

## Alert and error sources

- PostHog error tracking (Bradwell Production, project 314262) is the
  single place to triage errors from the backend and the web client.
  Every backend `error` log and every client `captureClientError` becomes
  a `$exception` event grouped into an issue (`$exception_issue_id`).
  Backend events come from `posthog-node` or `posthog-python`, client
  events from `web`. Read `(doc 'posthog)`.
- Kibana alert rules post on-call alerts: EKS deployment unavailable,
  node memory pressure, node not ready, deployment crash looping, LLM
  rate rules, Claude prompt cache regression and high Claude token
  volume. The Generic Error Query Prod rule is disabled; PostHog replaced
  it. Golem keeps its own Kibana error rule. Read `(doc 'elasticsearch)`
  and its `references/alerting.md` before reading or changing rules.
- Elasticsearch logs (`logs-generic.otel-default`, filter
  `service.environment == "prod"`) hold the evidence: warnings, timing
  logs, pod timelines. Errors that never reach `error` level, such as a
  hung pod, show up only here.
## Errors versus alerts

Policy: root `AGENTS.md` "Error reporting" and the repo's
`.agents/skills/error-handling/SKILL.md`.

- **Errors** mean someone must fix code or data. Every backend `error`
  log and client `captureClientError` lands in PostHog error tracking.
  They page nobody and don't post to Slack by default. Triage them in
  PostHog; track fixes in Linear.
- **Alerts** mean on-call must act now: an SLA breach, a growing backlog,
  severe infrastructure degradation. They post to `#production-alerts`
  and must say what on-call should do.
- `warn` is a degraded or retried operation, or an outcome that is normal
  once but suspicious in volume, such as a 400 (a validation bug can
  cause a surge). `info` is an expected outcome whose rate says nothing,
  such as a 404 for a deleted resource. Neither is an error. In the
  status report, compare each service's top warnings with the previous
  7 days: a jump in a warning's rate can be the first sign of a fault.

## Triage

1. Identify the signal: alert, PostHog issue, Slack message or Bob's
   report. Get its time in Israel time and UTC, its trace ID, user and
   replay or issue link.
2. Scope: how many users and organizations, since when, still
   happening? Compare with the previous 7 days. One user during their
   own unusual load is not an outage.
3. Locate: map client failures to a service with `operation`,
   `base_url` and `status`, then read that service's prod logs by trace
   ID, pod and 5-minute bucket. Check deploys and the known-issues note.
4. Classify severity: incident (many users or a core flow down, act
   now), degraded (partial or self-healing, watch and file), or noise
   (expected outcome logged as error, duplicate or flaky alert).
5. Act within the role: for an incident, tell Bob at once with the
   suggested mitigation (rollback, restart, flag) and wait for approval.
   Otherwise record it in the known-issues note and propose a Linear
   issue or a sub-session for the fix.
6. Report verified facts separately from inference, and name what you
   couldn't check.

## Signal hygiene

Every triage should leave the signals better. Propose, don't apply:

- **Missing alert:** a user-visible failure that only Bob or a customer
  noticed, or that showed only in warn logs (such as a hung pod). Suggest
  an alert for that flow's SLA, its source (Kibana rule or service
  `SLACK_ON_CALL_ALERT_CHANNEL_ID`), threshold and on-call action.
- **Spamming alert:** fires repeatedly without action, duplicates another
  alert, or recovers on its own. Suggest a new threshold, window,
  grouping or removal, with its firing history as evidence.
- **Error handling:** an expected outcome logged at `error` (400,
  invalid input, retried timeout) should drop to `warn` or `info`; a
  real fault returned as a user error (such as a timeout reported as a
  bad file) or swallowed without logging should be fixed; changing
  values in messages that split one PostHog issue into many should move
  to fields; client calls should retry retryable failures before
  reporting.

## Slack channels

- `#production-alerts` (`C0CM8BH5SF4`): the single on-call channel.
  Kibana's Slack Production Alerts connector, the PostHog "issue spiking"
  Hog Function and services' `SLACK_ON_CALL_ALERT_CHANNEL_ID` post here.
- `#posthog-errors` (`C0B7TPUE6LB`): PostHog "Post to Slack on issue
  created", one message per new error-tracking issue. Golem replies in
  threads. Backend exception messages are redacted, so the issue name
  carries the meaning (BRA-2273).
- `#aws-production-alerts` (`C09LE759C9G`): AWS alerts for production.

Other alert channels are no longer relevant to on-call.

No Slack token is configured in authinfo, so read Slack through Bob or
the Chrome skill. Post nothing without Bob's approval of the exact text.

## Status report (last 24 hours)

Run sources in parallel kernel evaluations and keep each query bounded.

1. PostHog exceptions: group `$exception` events by `$exception_issue_id`,
   first type and value, `$lib`, with count, unique users and first and
   last times. An issue is new if it has no event in the 7 days before the
   window. For client request failures, also group by `operation`,
   `base_url`, `status` and `axios_code` to find the failing service.
2. Kibana alerts: `(es:mcp "observability_get_alerts" "start" "now-24h"
   "includeRecovered" t)`.
3. Elasticsearch prod logs: `(es:triage :since "24h")` by service, then
   by message for suspicious services. Its `error_docs` column counts
   span exception events (`attributes.error.id`), which are mostly
   expected 4xx responses and cancellations, not errors; check their
   `attributes.error.grouping_name` before reporting any. For a
   suspicious service or pod, use
   `es:timeline`, or `observability_get_logs` with a pod KQL filter.
4. Deploys and rollbacks in the window, when a spike starts at a deploy.

Correlate client 5xx and network failures with backend warnings and pod
timelines before naming a cause. Separate verified facts from inference.

## Report format

- Lead with the verdict: quiet, degraded or incident.
- New issues first, then ongoing known issues with any change, then a
  one-line list of quiet sources.
- For each issue: symptom, affected users, window, likely cause, evidence
  links and the suggested next step.
- Give times in Israel time (UTC+2 in winter, UTC+3 in summer), with UTC
  in parentheses. Bob's Slack shows Israel time.
- List proposed alert and error-handling fixes from signal hygiene.
- End with decisions for Bob.
