# Known issues

Check a report against these before investigating from scratch.

- An intermittent thin cream outline near the frame bottom, absent from Metal readbacks, has no identified source.
- A partly drawn Mentat response card outline matches an interrupted `:stroke-end` trace. Take two snapshots about a second apart before calling it stuck.
- A response card outline can briefly extend past the card while streaming with tool calls. Changing Bmacs anchor commits did not fix it in isolation, so get a snapshot or RPC capture from a recording session, such as Gist Orchestrator in bradwell-monorepo, before changing anything.
- Filled decorations can cover the animated cursor despite the cursor-above-decorations contract, because Metal draws the cursor below Core Animation.
- If the region highlight or cursor extends into a response card's bottom padding, put point on the closing newline and toggle only its `line-spacing` overlay in isolated Bmacs. Compare Cocoa and Metal if the renderer is in doubt: Emacs includes the extra spacing in the newline glyph's height on both. Move the spacing to an existing visible blank buffer row when available; a newline in an overlay string can look identical but leave no buffer row for pixel scrolling to stop on. In the same replay before and after, capture the active selection and cursor at the closing newline and compare the outline. In the patched replay, load `pixel-scroll` and scroll in small steps through the gap. Verify that `window-start` can be the spacer and `window-vscroll` (with pixel units) can rest inside its added height, then continue into the next visible row; a screenshot alone cannot distinguish that from a jump over the gap.
- A card bottom edge crossing into the next prompt has two fixed causes: Mentat measuring through hidden usage rows, and `gpu-decoration-region` putting a region end above window-start at the window top. On an older Bmacs, an edge at the window top when the card ended above it is the latter; compare the requested and drawn `:rect`.
- `gpu-decoration-animate` with `:rect` and `'spring` fails with "Property cannot animate with keyframes".

## Scroll jumps and stalls

Identify the exact input, direction, and whether the transcript was following or streaming. In the affected buffer, resolve the key binding and read the window's size, start, and pixel `window-vscroll` without moving it. Match the relevant fold state and geometry in an isolated replay. Saved history reconstructs the conversation, not the live viewport; don't copy a buffer line number blindly between them.

Repeat the actual binding in the isolated command loop and compare with the underlying scroll command from the same viewport. Record `window-start`, pixel `window-vscroll`, point, and follow state before the command, after each step of a custom wrapper, and after redisplay. If the scroll moves correctly but cursor restoration sends point to the transcript end, check for `count-lines` fed to `move-to-window-line`: hidden and wrapped rows make buffer-line counts differ from display-row indexes, and landing at the end can re-enable follow and snap the viewport back. A clean wheel probe does not rule out a page-key bug, or vice versa.
