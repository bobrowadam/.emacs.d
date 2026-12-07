# Known issues

Check a report against these before investigating from scratch.

- An intermittent thin cream outline near the frame bottom, absent from Metal readbacks, has no identified source.
- A partly drawn Mentat response card outline matches an interrupted `:stroke-end` trace. Take two snapshots about a second apart before calling it stuck.
- A response card outline can briefly extend past the card while streaming with tool calls. Changing Bmacs anchor commits did not fix it in isolation, so get a snapshot or RPC capture from a recording session, such as Gist Orchestrator in bradwell-monorepo, before changing anything.
- Filled decorations can cover the animated cursor despite the cursor-above-decorations contract, because Metal draws the cursor below Core Animation.
- Mentat's response-bottom line spacing can stretch region highlights and the newline cursor into the space below the last text row, in both screen and Metal images. Emacs includes the extra spacing in the newline glyph's height, even upstream, so treat it as a Mentat layout artifact, not a GPU defect. No layout fix has been validated.
- A card bottom edge crossing into the next prompt has two fixed causes: Mentat measuring through hidden usage rows, and `gpu-decoration-region` putting a region end above window-start at the window top. On an older Bmacs, an edge at the window top when the card ended above it is the latter; compare the requested and drawn `:rect`.
- `gpu-decoration-animate` with `:rect` and `'spring` fails with "Property cannot animate with keyframes".
