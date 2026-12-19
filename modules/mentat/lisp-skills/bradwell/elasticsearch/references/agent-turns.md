# Webapp agent turn usage and latency

- Webapp agent turns and caching: stream_timing also has
  attributes.cache_read_tokens, cache_write_tokens, outcome and
  first_content_ms. `webapp_agent_turn_usage` logs once per turn with
  attributes.input_tokens (uncached only), cache_read_input_tokens,
  cache_creation_input_tokens and output_tokens summed over the turn's
  calls. It also has response_mode (fast, standard, deep; absent before
  modes were logged), session_source (web_app, word_addin, outlook_addin,
  teams, whatsapp, chrome_extension), request_to_first_text_ms,
  request_to_stream_end_ms, iterations, completed_with_text and user_id,
  so it answers per-mode or before/after-deploy speed questions in one
  STATS: EVAL a period from a deploy timestamp, then report turns,
  median first-text and end times, p90 end, share over 60 s and mean
  output_tokens BY period, mode or source. Split by session_source,
  because clients differ several-fold, and say these are latency, not
  quality, figures. chats-service logs `Webapp agent request without a
  response mode; using the default` when an old client omits the mode.
  `webapp_agent_request` starts each turn with raw_message_count,
  the messages sent after any compaction checkpoint, so a drop to 1 marks
  the compacted turn. `tool_call_executed` has attributes.tool_name plus
  tool-specific fields, such as requested, found, message_ids and
  latency_ms for recall_conversation. chats-service's `Conversation
  compacted` has camelCase fields (sessionId, inputTokens,
  compactedInputTokens, compactedMessages, durationMs). Join to
  research-service events by sessionId → session_id and timestamp.
