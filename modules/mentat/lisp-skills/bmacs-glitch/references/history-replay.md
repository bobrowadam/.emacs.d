# Replay saved session history

```lisp
(bmacs-glitch:replay-history evaluate session-file :start 21097 :end 21101)
```

Renders lines of a Pi session JSONL file as a get_entries response, the
path Mentat takes when reopening a session. Use it for glitches in durable
history; use CAPTURE-RPC-FIXTURE for live streaming. A slice renders on
its own: its first entry becomes the root. Private-profile sessions live
under ~/.pi/agent-private/sessions/, so take the path from the registry's
:session-file rather than guessing a directory. If Bob points to an existing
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

To find turns from a screenshot or a report that names clock times,
convert those local times to UTC first: transcript timestamps are UTC.
Scan that window for user prompts, mentat-peer-message entries and
assistant entries with stopReason stop, printing line numbers, then
replay from the prompt before the first reported turn so neighboring card
boundaries and timestamps show. Compare what the replay shows with the
report before fixing anything: a relayed description can misname which
box, header or timestamp is wrong.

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
Count a distinctive phrase before and after replacement. In batch ERT
that feeds get_entries directly, call
`(mentat--buffer-sync-open-response-card)` before asserting invisibility
of the final reply: the last open fold may not have synchronized yet.
For graphical checks, redisplay the displayed replay buffer before probing.

## Stray fences in peer replies

1. Inspect the saved `mentat-peer-message` entry's `details.text`, not just
   `content`: the card renders the former, not the model envelope. For a
   hidden block, check `mentat--references-strip` with the specific info
   string (e.g. `mentat-outcome`) before changing generic Markdown handling.
   Filter the displayed copy, not the wire payload, so saved history also
   renders correctly.
2. Replay the entry and expand the sender row with `button-activate` as
   below. Assert that the last prose before the block survives and neither
   the metadata nor its closing fence follows it. A folded reply omits the
   entire body, so absence alone can pass even when the leak remains.

## Blank background transcripts

1. If `buffer-size` is positive, inspect `overlays-in` read-only. Compare
   `overlay-start`, `overlay-end`, `invisible` and `mentat-peer-fold` with
   the buffer bounds. A full-buffer invisible fold hides even its own header.
2. In isolated live-event and history fixtures, follow a handoff with a
   reply. Set `details.inReplyTo` on the incoming `mentat-peer-message`
   for the reply only. `replyRequired` requests an answer, not a fold.
   End the reply turn without a trailing question or questions card, since
   either opens it. Before redisplay or the next user prompt, run:

   ```elisp
   (mentat--buffer-rerender-for-width (current-buffer))
   (mentat--buffer-sync-open-response-card)
   ```

   Keep this order: rebuilding before the first sync can collapse an
   untracked overlay to `point-min`, then sync extends it to the stream end.
   A normal displayed replay or a prompt that closes the fold can mask it.
3. Check both headers, message bodies and assistant turns separately.
   A folded card omits its body from the buffer, but an overlay hides the
   assistant text. Use `search-forward` for presence and `invisible-p` at
   `(match-beginning 0)` for visibility. Both headers and the whole handoff
   turn should be visible. Append a user prompt and verify it stays visible.
4. In the isolated frame, capture the defaults, then find each sender anew
   and run `(button-activate (button-at (line-beginning-position)))`.
   Capture again after redisplay. Each disclosure should toggle its own
   message and work together without hiding the next header or prompt.

## Compare a real Pi send with forced replay

1. Follow the skill's full isolation procedure, but use the installed Pi
   executable instead of `/usr/bin/false`. Before sending, verify that
   `(mentat--profile-default-directory)` and `mentat-registry-file` resolve
   inside the fixture and `symbol-file` points at the intended worktree.
   If Pi cannot resolve extension imports in a fresh worktree, set `NODE_PATH`
   only in the daemon to a matching checkout's `pi-extensions/node_modules`.
2. For transport and rendering checks without a model call, configure a
   fixture-only `openai-completions` provider in the private Pi `models.json`
   with a loopback `/v1` URL and dummy key. Select it explicitly with
   `mentat-pi-arguments` (`--model provider/model`). Have the loopback server
   verify the unique prompt and stream a content delta, stop and `[DONE]`.
   This exercises real Pi RPC and persistence, not a live model or composer.
3. Create `view` with `(mentat--buffer-create)` in the fixture directory.
   Call `mentat--buffer-attach-session` with that root, `:role :none` and a
   `:ready-handler` that calls `(mentat--buffer-submit view prompt)`. Wait for
   settlement. Check daemon messages for RPC handler errors even if the final
   text looks right: completion can mask a broken streaming update.
4. Save rendered text and relevant properties in `(mentat--buffer-buffer view)`.
   Inspect `line-prefix` strings and their `display` properties too; right-aligned
   labels can be absent from plain buffer text. Verify the session JSONL path
   is private. Force reconstruction rather than the unchanged-history fast path:

   ```elisp
   (setq replay-result nil)
   (mentat--buffer-invalidate-history-identity view)
   (mentat--buffer-reload-history
    view (mentat--buffer-session view) nil
    (lambda (_) (setq replay-result :done))
    (lambda (_ err) (setq replay-result err)))
   ```

   Wait for `:done` before comparing the same text and properties. Report any
   error separately from the final-state comparison. Stop the listener and
   daemon on all exits.

To reconstruct a live-shaped fixture from saved entries, preserve the
run boundaries and relevant durable run markers as entry_appended events.
A custom_message entry becomes a message with role "custom" and its
customType, content, display, details and timestamp. Do not turn metadata
into messages. Between agent_start and agent_end, wrap assistant messages
in message_start and message_end. For streamed prose, send text_start,
text_delta and text_end updates for the same contentIndex before message_end;
a completion-only fixture can bypass rows created while streaming. Include
turn_end with the saved assistant message and toolResults so usage rows are
rendered: a hidden usage tail can make a separator's blank row drawable.
These events reconstruct the rendering path, not the original timing.
For a missing reply near a disclosure, see the folded-card procedure in
references/known-issues.md before narrowing the fixture to the final text.
