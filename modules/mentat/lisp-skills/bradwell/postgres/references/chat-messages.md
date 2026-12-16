# Chat history storage

chats-service owns these tables; research-py reads them directly for
some agent tools.

## Tables

- `sessions` (not `chat_sessions`): `id`, `user_id`, `title`, `model`,
  `agent_configuration` (jsonb), `shared_from_session_id` and
  `shared_by_user_id` (set on a copy made by sharing), `created_at`,
  `updated_at`.
- `messages`: `id`, `session_id`, `user_id`, `role`, `created_at`. Order
  a session's messages by `created_at`.
- `message_parts`: `message_id`, `type`, `data` (jsonb), `"order"`,
  `created_at`. Order a message's parts by `"order"`; quote it, since it is a
  keyword.
- `conversation_compactions`: one row per session with `session_id`,
  `through_message_id` and `summary` (jsonb), and no `created_at`.
  Messages up to `through_message_id` are covered by the checkpoint.

## Part types and their `data`

- `text` and `reasoning`: the text is `data->>'text'`.
- `data-tool-call`: `tool`, `args` (a JSON string, not jsonb), `status`,
  `tool_call_id`, and sometimes job fields such as `jobId` and `total`.
  Tool results are not stored. To learn what a tool returned, rerun it or
  read the assistant text that followed.
- Tool names starting with `__`, such as `__conversation_compaction`, are UI
  activity markers, not model tool calls.

## Rebuilding what the agent saw

chats-service's `toWebappAgentMessageInput` turns stored parts into the
agent's history; a direct read that stands in for it must apply the same
mapping, or recalled history differs from what the model was given:

- Drop `data-tabular-review` parts and `data-tool-call` parts whose
  `data->>'tool'` starts with `__`.
- Flatten `text` and `reasoning` parts to `{type, ...data, order}`; other
  part types keep `data` nested.
- Empty `data->'documents'` on `data-skill` parts.

Before swapping a chats-service endpoint for a direct read, compare both
over every session in the local database; differences show up only in
real histories, not in unit fixtures.

## Pitfalls

- Filter parts by `type` before reading or searching `data`: tool-call parts
  outnumber text parts about ten to one, and their `args` can hold whole
  drafted documents. Full-text search over `data::text` of every part of a
  large chat took over 30 times longer than over its text parts alone.
- Always limit to one session through `messages.session_id`;
  `message_parts` has no session column.
