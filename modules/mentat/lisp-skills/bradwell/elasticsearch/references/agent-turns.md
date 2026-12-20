# Webapp agent turn usage and latency

- `webapp_agent_turn_usage`, once per turn: input_tokens (uncached),
  cache_read/cache_creation_input_tokens, output_tokens, response_mode
  (absent before modes), session_source, request_to_first_text_ms,
  request_to_stream_end_ms, iterations, completed_with_text, user_id,
  session_id. No model: take per-model cost from Postgres
  `ai_usage_events`. One STATS BY mode, source or a deploy-derived
  period gives turns, median and p90 first-text and end times, share
  over 60 s and output tokens. Split by session_source, since clients
  differ several-fold; call these latency, not quality, figures.
- stream_timing has cache_read/write tokens, outcome, first_content_ms.
- `tool_call_executed` has tool_name, latency_ms and tool fields, but
  no response_mode: STATS both events BY attributes.session_id, keep
  sessions with one mode, and join in Lisp.
- `webapp_agent_request` has raw_message_count; a drop to 1 marks the
  compacted turn. chats logs `Webapp agent request without a response
  mode; using the default` for old clients.
- chats' `Conversation compacted` uses camelCase (sessionId,
  inputTokens, compactedInputTokens, compactedMessages, durationMs);
  join to research events by sessionId → session_id and timestamp.
