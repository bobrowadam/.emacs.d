# Investigating large agent contexts

- To investigate a large context after compaction, list `Conversation
  compacted` events in the deploy window, then filter research-service
  stream-timing rows with `attributes.session_id IN (...)` for those chats.
  For each event, compare the previous, first post-event, and next turns'
  iteration-1 rows. Use the model's actual `input_tokens`, not chats-service's
  estimates, and compare like models. On Anthropic calls, subtract
  `cache_read_tokens` and `cache_write_tokens` from that total for the
  uncached portion of the first call; turn usage sums all iterations.
  A large uncached portion already present before compaction points to
  per-turn material such as attachment lists, not restored history. To
  measure growth *within* the compacted turn, include later iterations up
  to the next turn and line up the biggest jumps with intervening
  `tool_call_executed` events. Distinguish a large starting prompt from
  new tool results; list the number of events and distinct chats so one
  repeat compaction doesn't inflate the sample.
- To identify what made the Anthropic turn-start prompt large, count
  attachment and proposal-review rows for the affected chats before
  retrieving any content. Treat counts as clues, not token attribution.
  The newest user message and appended working context sit after the
  cache mark; Langfuse does not record that working context.
  To size it, rebuild that block with the deployed code from the
  session's prod rows (attached files, proposal reviews,
  assistant-created files) and count it with claude_bedrock's
  bedrock_token_count, reading BEDROCK_API_KEY from SSM
  /bradwell/dev/bedrock-api-key into the child's environment only.
  Explain it to Bob as what the text is and why it is billed uncached,
  not as "a block", and label any cause not yet measured as a guess.
