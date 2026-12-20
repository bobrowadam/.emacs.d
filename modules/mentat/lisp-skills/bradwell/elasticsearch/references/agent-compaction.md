# Compaction, recall and large agent contexts

- List `Conversation compacted` events (chats-service, camelCase
  `attributes.sessionId`) in the window, then filter research-service
  stream-timing rows by `attributes.session_id IN (...)`. Per event compare
  the previous, first post-event and next turns' iteration-1 rows, using
  `input_tokens` on like models. On Anthropic, subtract cache read and
  write tokens for the uncached part; turn usage sums all iterations. A
  large uncached part before compaction points to per-turn material, not
  restored history. Line up later iterations' jumps with
  `tool_call_executed`. Count events and distinct chats so one chat's
  repeats don't inflate the sample.
- recall_conversation rows: `attributes.tool_name` (not `tool`); ID calls
  carry `requested` and `message_ids` (a string when single), query calls
  only `chars`. To see what was recalled, look up the IDs' `role` and
  `created_at` in prod `messages` and count user messages after each up to
  the call: 1 means the newest prior reply. Count users, not assistants:
  the current turn's assistant row already exists. A recall is
  post-compaction when that chat compacted between the turn's user
  message and the call.
- Weigh record changes against all compactions: text kept in the record
  is resent every turn until the next compaction; a recall costs one step
  once. To judge turns without recall, read the prior reply (text plus
  tool names), user message, reply and next user message; a correction
  there is the signal. Report verdicts only.
- For a large Anthropic turn-start prompt, count attachment and
  proposal-review rows first; counts are clues, not attribution. The
  working context after the cache mark is missing from Langfuse: rebuild it
  with deployed code from prod rows and count it with claude_bedrock's
  bedrock_token_count (BEDROCK_API_KEY from SSM
  /bradwell/dev/bedrock-api-key, child env only). Name the text and why
  it is uncached; label unmeasured causes guesses.
