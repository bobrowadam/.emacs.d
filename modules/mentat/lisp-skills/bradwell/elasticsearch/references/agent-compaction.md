# Compaction, recall and large agent contexts

- List `Conversation compacted` events (chats-service, camelCase
  `attributes.sessionId`) in the window, then filter research-service
  stream-timing rows by `attributes.session_id IN (...)`. Per event compare
  the previous, first post-event and next turns' iteration-1 rows, using
  the model's `input_tokens` on like models. On Anthropic, subtract
  `cache_read_tokens` and `cache_write_tokens` for the uncached part; turn
  usage sums all iterations. A large uncached part before compaction points
  to per-turn material such as attachment lists, not restored history. For
  growth within the turn, line up later iterations' jumps with
  `tool_call_executed` events. Count events and distinct chats so one
  chat's repeats don't inflate the sample.
- recall_conversation rows: `attributes.tool_name` (not `tool`); ID calls
  carry `requested` and `message_ids` (a string when single), query calls
  only `chars`. To see what was recalled, look up the IDs' `role` and
  `created_at` in prod `messages` and count user messages after each up to
  the call: 1 means the newest prior reply. Count users, not assistants:
  the current turn's assistant row already exists. A recall is
  post-compaction when that chat compacted between the turn's user
  message and the call.
- To find what made the Anthropic turn-start prompt large, count
  attachment and proposal-review rows before reading any content; counts
  are clues, not token attribution.
  The newest user message and appended working context sit after the
  cache mark; Langfuse does not record that working context.
  To size it, rebuild that block with the deployed code from the
  session's prod rows (attached files, proposal reviews,
  assistant-created files) and count it with claude_bedrock's
  bedrock_token_count, reading BEDROCK_API_KEY from SSM
  /bradwell/dev/bedrock-api-key into the child's environment only.
  Tell Bob what the text is and why it is billed uncached, not "a
  block"; label any unmeasured cause a guess.
