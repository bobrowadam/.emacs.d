# Editing alert rules and dashboards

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
