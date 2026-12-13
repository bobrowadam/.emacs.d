# Replay saved session history

```lisp
(bmacs-glitch:replay-history evaluate session-file :start 21097 :end 21101)
```

Renders lines of a Pi session JSONL file as a get_entries response, the
path Mentat takes when reopening a session. Use it for glitches in durable
history; use CAPTURE-RPC-FIXTURE for live streaming. A slice renders on
its own: its first entry becomes the root. If Bob points to an existing
transcript entry, use SESSIONS:SEARCH-TRANSCRIPT (DOC 'SESSIONS) with the
session ID and a distinctive phrase to get session_file and the match's
line. Replay just that line when it stands alone: using the actual
record catches old payload shapes a synthetic fixture may miss, without
opening the rest of the conversation in the isolated editor.
When replacing transcript text with VUI controls, mount the fragment
inside a component row. Replay computes response bounds from component
markers or text content and treats a bare fragment as a text node.
For a compact row with details on demand, probe both states: assert the
status is present and raw diagnostics are absent, then activate the
rendered button and compare the revealed text, including any log path,
with the original record. Capture the frame before STOP when appearance
matters beyond state.

For missing Learning patches, see Learning receipt patches in
references/known-issues.md.

To check a rendering change on every path, feed the same saved records
live, replay that capture, then REPLAY-HISTORY the records, and compare
the visible text of each buffer. Prefer fresh views. REPLAY-HISTORY needs
an unused buffer name; diagnostic replay creates its own view. Only when
feeding get_entries directly with mentat--buffer-handle-entries into a
populated fixture, call (mentat--buffer-reset-transcript VIEW) first:
otherwise the same reply can appear twice. Do not pre-reset when testing
mentat--buffer-replace-history; it checks identity and resets when needed.
Count a distinctive phrase before and after replacement.

For live events, wrap each record's
message in message_start and message_end between agent_start and
agent_end. A custom_message record becomes a message with role
"custom" and its customType, content, display, details and timestamp.
Saved lines are entries, not events, so they cannot be fed as-is.
Preserve relevant durable run markers in their original order by wrapping
custom entries as entry_appended events; don't turn metadata into messages.
For a missing reply near a disclosure, see the folded-card procedure in
references/known-issues.md before narrowing the fixture to the final text.
