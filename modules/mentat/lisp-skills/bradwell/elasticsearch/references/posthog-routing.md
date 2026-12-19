# Routing signals to PostHog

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
