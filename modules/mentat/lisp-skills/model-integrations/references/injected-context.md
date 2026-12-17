# Place injected context without breaking the cache

1. Keep the system prompt static. Render rarely changing content such as Ledger pins at
compaction in user-side text; marks made mid-history take effect at the next compaction.
2. Extension custom messages (sendMessage) always reach the model as labeled user messages
and keep the cache. Mid-conversation system messages depend on
compat.supportsMidConvoSystemMessages in pi-ai provider data; when false they merge into the
system prompt and invalidate it.
3. Claude Bridge folds all system messages into one appended block (read its src/); a changed
set rewrites it once.
4. Put bounded per-turn content next to the latest message once per run, frozen in a custom
entry keyed to its anchor, as mentat-runtime-signals.ts does. Never replace earlier copies.
