# Known issues

Check a report against these before investigating from scratch.

- Empty-looking Mentat buffer: before blaming scroll position, count
  visible characters (walk next-single-char-property-change with
  invisible-p) and list invisible overlays with their ranges and property
  names.  Zero visible characters with buffer text means an invisible
  overlay spans the transcript; an overlay with mentat-peer-fold covering
  point-min..point-max is a peer fold that a redraw collapsed and later
  extension stretched.  Record the overlay evidence for the fix session
  first; deleting that one overlay restores the view without a replay.

- Wrong icon color: inspect the actual glyph after fontification in each
  affected view, not just the helper's return value. For timestamp labels,
  read (get-text-property POS 'line-prefix), find the icon with string-search
  past the alignment space, then inspect (text-properties-at INDEX PREFIX).
  Compare face priority and font-lock-face: a row foreground can win over
  the icon, or Font Lock can restore the original colorless font spec.
  Preserve the icon font, and avoid leaving a competing colorless
  font-lock-face on the glyph. If a freshly generated glyph is correct but
  an open view is not, reproduce a warm activation: render the affected
  rows with the older code in isolated Bmacs, load the changed modules via
  mentat-load-changed-modules, and capture the same views after redisplay
  without reopening or replaying them. Regenerate the labels from the
  existing view model on activation; a fresh replay bypasses cached
  strings, and redisplay alone does not rebuild them.
- Delayed marker changes: in an isolated test, stub the RPC sender to save
  its callback. Toggle once and inspect both views before invoking it. If
  entry IDs need a separate lookup, check the preview before and after that
  lookup too. Complete the write with success, then repeat with failure and
  verify rollback to the saved mark. Check the explicit action sent on a
  second toggle while the first is pending: reading only saved state can
  send the same action twice.
- Missing live marker but correct History: compare the saved request ID
  with the displayed prompt's :entry-id and :ledger-cursor before debugging
  faces. For Pi user cursors, locate the first native message after the
  append cursor in get_entries order, then verify role and active branch.
  Matching the entire transcript by text can fail on an unrelated earlier
  prompt. Test a live append as well as replay, which already has IDs.
- Delayed state change after a key: trace command discovery, transport
  acknowledgment, durable update, and view refresh separately. In the
  isolated fixture, hold the RPC response callback and redisplay each
  affected view before releasing it, then deliver confirmation or refusal
  and check both again. Queue a second intent before settling the first
  when reversals are possible; a synchronous mock can hide a delayed UI or
  an older completion overwriting the latest intent. A handled RPC alone
  does not prove a durable change.


- An intermittent thin cream outline near the frame bottom, absent from Metal readbacks, has no identified source.
- A partly drawn Mentat response card outline matches an interrupted `:stroke-end` trace. Take two snapshots about a second apart before calling it stuck.
- A response card outline can briefly extend past the card while streaming with tool calls. Changing Bmacs anchor commits did not fix it in isolation, so get a snapshot or RPC capture from a recording session, such as Gist Orchestrator in bradwell-monorepo, before changing anything.
- Filled decorations can cover the animated cursor despite the cursor-above-decorations contract, because Metal draws the cursor below Core Animation.
- If the region highlight or cursor extends into a response card's bottom padding, replay the saved entries through the selected row, including any visible custom receipt appended after the answer; it can be the response card's actual closing row. Match point in `state.eld` to the closing newline or the following blank row, then inspect `(get-char-property POS 'line-spacing WINDOW)` on both — omitting WINDOW can miss window-specific chrome overlays. Toggle only the spacing overlay at the affected position in isolated Bmacs to confirm the cause. Compare Cocoa and Metal if the renderer is in doubt: Emacs includes the extra spacing in the newline glyph's height on both. Move the spacing to an existing visible blank buffer row when available; a newline in an overlay string can look identical but leave no buffer row for pixel scrolling to stop on. In the same replay before and after, capture the active selection and cursor at the closing newline and compare the outline. Also approach the spacer from the adjacent content using the actual line-motion binding (for example, `(execute-kbd-macro (kbd "C-p"))`), recording point and its spacing after each step. A normal-height cursor at the closing newline does not rule out a tall cursor on the now-selectable spacer. In the patched replay, load `pixel-scroll` and scroll in small steps through the gap. Verify that `window-start` can be the spacer and `window-vscroll` (with pixel units) can rest inside its added height, then continue into the next visible row; a screenshot alone cannot distinguish that from a jump over the gap.
- If only the cursor crosses the border, check whether point is already on the padded blank row. Replay the actual previous/next-line bindings in both directions, and verify pixel scrolling can still rest inside the spacer.
- A card bottom edge crossing into the next prompt has two fixed causes: Mentat measuring through hidden usage rows, and `gpu-decoration-region` putting a region end above window-start at the window top. On an older Bmacs, an edge at the window top when the card ended above it is the latter; compare the requested and drawn `:rect`.
- For a stray horizontal rule below a tool group, match its one-pixel rectangle and row anchor in `state.eld` before treating it as a card edge or scroll artifact. Compare history reopening with a live-shaped feed of the same saved turn (see [history replay](history-replay.md)); reopening alone can skip the streamed separator. Check for visible, non-usage content on both sides within the same response segment. Expand the job with `RET` and check both the full reply and the native divider: the job can own the answer even when expanded, leaving visible tool work but no answer below the rule. For the before/after check, compare the spacer row's window position and the native card outline after redisplay; removing the line should not remove its spacing or change ownership. Run an ordinary tool-to-answer reply as a graphical positive control and check that its native divider still aligns with the separator row — absence alone also passes if all dividers are broken.
- `gpu-decoration-animate` with `:rect` and `'spring` fails with "Property cannot animate with keyframes".

## Replies hidden in folded cards

1. Replay the saved turn from its initiating prompt through the final assistant message, including any intervening tool turns and notices. Expand the suspected disclosure with `RET`. If the missing text appears, trace which card claimed the reply before investigating renderer clipping.
2. Distinguish what started the run from what arrived during it. Read the Pi branch's run markers and message ordering, and trace the producer that starts a run versus the producer that appends context to an existing one. The last notice before an answer is not evidence that it owns the answer. If fixing ownership, use durable evidence of the actual trigger and leave uncertain replies visible.
3. Check both directions in the live-shaped fixture, its recorded replay, and saved history: a prompt answer stays visible while job output is folded, and a confirmed job-started reply still folds and can be expanded. Probe for a distinctive phrase after the preview line; the preview itself cannot tell the two cases apart.

## Learning receipt patches

Replay the actual saved receipt and open its card. If the patch is missing,
check the full receipt hash with `git -C REPO cat-file -t HASH` in the
worker's skill repository. Compare it with the repositories resolved from
`mentat-learning-skill-roots` in the running editor: the saved receipt
carries a hash, not a repository path. Match those roots in the reproduction
and await the asynchronous lookup. Verify the actual patch appears inline
with the formatted worker notes, not just a heading or loading text, and
that no second diff buffer opens.

## Scroll jumps and stalls

When a video is available, characterize the motion before choosing a replay.
Get the frame rate and dimensions with `ffprobe`; make a contact sheet with
`ffmpeg -i INPUT -vf 'fps=4,scale=840:-2,tile=3x6' -frames:v 1 SHEET.png`
to locate the interesting interval. Use every original frame in that
interval for rapid jitter: sparse samples can miss reversals. Decode a
high-contrast transcript crop to grayscale raw video with FFmpeg, then
match a fixed patch from the first frame at nearby vertical offsets in
later frames (minimize mean absolute pixel difference). Compare two
separate text patches and a stationary UI region to distinguish viewport
motion from a moving decoration or the whole window moving. Report direction,
range and final displacement; distinguish Retina image pixels from logical
scroll pixels. Screen motion does not identify the input: if available,
inspect only wheel events in Emacs's `recent-keys` for direction and delta,
not as a timestamped log of the recording.

Identify the exact input, direction, and whether the transcript was following or streaming. In the affected buffer, resolve the key binding and read point relative to `point-max` and the window's size, start, and pixel `window-vscroll` without moving the view. Match the relevant fold state and geometry in an isolated replay. Compare line and tool-group counts: history replay normally starts at the latest compaction, while a live transcript can retain earlier turns. If the live view includes earlier history, set the replay's compaction depth before rendering; in the isolated evaluator, a filter on `mentat--buffer-compaction-aware-entry-path` can pass `most-positive-fixnum` as its depth to render the full path. Report any remaining mismatch; don't copy a live buffer line number blindly into the replay.

For a report from the bottom, put point at `point-max` and align the isolated viewport with follow enabled before each independent trial. Compare the first upward input and repeated inputs, then keep the bottom-aligned viewport, suspend follow, and move point up one visible row with `(vertical-motion -1 WINDOW)`. Redisplay and verify that point stayed above the end; otherwise the follow repair can silently make both trials start at `point-max`. Run the actual binding in the isolated command loop and compare with the underlying scroll command from the same starting state. For a precision wheel trial, pass a Bmacs-shaped event to `execute-kbd-macro`, for example `(vector (list 'wheel-up (posn-at-x-y 100 160 WINDOW) 0 nil '(0.0 . 1.0)))` for a 1-pixel upward scroll over the transcript. Check the command in the pre/post hooks to confirm it reached the configured handler. For gesture jitter, replay a sustained burst with representative small same-direction deltas and any zero-delta ticks seen in the input sample. Check viewport progress after each dispatch, not just the first step or net displacement: both can hide reversals. A clean replay exercises Emacs dispatch and redisplay, not physical trackpad input or native event translation. Record `window-start`, pixel `window-vscroll`, point, and follow state before the command, after each step of a custom wrapper, and after redisplay. If the scroll moves correctly but cursor restoration sends point to the transcript end, check for `count-lines` fed to `move-to-window-line`: hidden and wrapped rows make buffer-line counts differ from display-row indexes, and landing at the end can re-enable follow and snap the viewport back. A clean wheel probe does not rule out a page-key bug, or vice versa.

When Bob reports a conversation buffer as empty, count its visible characters (walk `next-single-char-property-change` on `invisible`, summing spans where `invisible-p` is nil) and list invisible overlays with their ranges before blaming scroll position: an invisible overlay spanning `point-min` to `point-max`, such as a peer-turn fold whose start collapsed during a redraw, hides the whole transcript while the size looks normal. Deleting only that overlay restores the view once the evidence is recorded.
