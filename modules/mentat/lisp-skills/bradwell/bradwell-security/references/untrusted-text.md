# Trace third-party text into the agent and memory

Use for findings where forwarded mail, quoted threads, documents or other
third-party text could steer the agent or become user memory.

1. Follow the text from the channel to research. Email runs
   `splitMessage`/`turnText` in agents-service, chats `channel-turns`
   wraps the result in one user `text` part, and research
   `save_background_insights` starts extraction.
2. Background memory reads `typed_text`: every `text` part of the latest
   user message plus earlier turns replayed from stored history. `data-*`
   parts (attachments, selections) never reach it. Text embedded in a
   `text` part counts as the user's own words and passes the
   verbatim-evidence check, however clearly it is fenced.
3. Fix at the part boundary: carry third-party text as its own `data-*`
   part with a chats part handler for persistence and a research
   `PART_CONVERTERS` entry that renders it for the agent. A per-turn flag
   or a separate memory-text field misses later turns, which replay the
   stored parts. Turning memory off for a channel is the blunt fallback.
4. Check the agent's own `remember` tool separately. A prompt is its only
   guard against injected instructions, so flag it, even when the finding
   covers only background extraction.
5. Check the web client renders sessions that contain the new part, since
   channel chats open in the web app.
