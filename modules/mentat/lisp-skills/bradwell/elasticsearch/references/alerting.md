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
- RULE and RULE-STATUS need the full rule ID; a prefix returns 404. Use
  FIND-RULES by name to get it.
- Rules share connectors: match a notification to its rule by the action
  template, not the rule name.

Also (doc 'elasticsearch NAME) for:
- "alert-runbooks": before acting on pod hanging or crash looping alerts
- "posthog-routing": sending triage-level signals to PostHog
- "alert-editing": before changing a rule, query or dashboard
