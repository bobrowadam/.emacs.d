# Trace third-party text into the agent and memory

1. Follow the text from the channel to research. Email runs
   `splitMessage`/`turnText` in agents-service, chats `channel-turns`
   wraps it in one user `text` part, and research
   `save_background_insights` starts extraction.
2. Background memory reads `typed_text`: every `text` part of the latest
   user message plus earlier turns replayed from history. `data-*` parts
   (attachments, selections) never reach it. Text inside a `text` part
   counts as the user's words and passes the verbatim-evidence check,
   however it is fenced.
3. Fix at the part boundary: a `data-*` part with a chats handler for
   persistence and a research `PART_CONVERTERS` entry for the agent. A
   per-turn flag misses later turns, which replay stored parts. Turning
   memory off per channel is the blunt fallback.
4. Flag the agent's `remember` tool separately; only a prompt guards it
   against injected instructions.
5. Check the web client renders the new part in channel chats.
