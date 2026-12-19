# Webapp agent context size

- Webapp agent context size: research-service logs
  `webapp_agent_model_stream_timing` (body.text) once per model call, with
  attributes.input_tokens (cached and uncached together),
  attributes.iteration (1 is the turn's first call), attributes.session_id
  and attributes.model. Bucket input_tokens for how large prod contexts
  get. The logs carry no turn ID, so for growth within a turn KEEP
  @timestamp, session_id, iteration and input_tokens, SORT by session_id
  and @timestamp, and start a new turn wherever iteration does not
  increase; growth is the turn's peak minus its first call. Select
  sessions by a STATS MAX(input_tokens) prefilter first, because the raw
  rows of all sessions exceed the 10,000-row LIMIT. Related events: `webapp_agent_context_budget_reached` (the agent
  stopped calling tools near the input limit; has next_context_tokens and
  max_input_tokens) and `context_management_applied` (Anthropic cleared old
  tool results). `deployment.environment == "prod"` filters these.
