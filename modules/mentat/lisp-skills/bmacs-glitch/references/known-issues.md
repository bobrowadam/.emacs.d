# Known issues

Check a report against these before investigating from scratch.

- An intermittent thin cream outline near the frame bottom, absent from Metal readbacks, has no identified source.
- A partly drawn Mentat response card outline matches an interrupted `:stroke-end` trace. Take two snapshots about a second apart before calling it stuck.
- A response card outline can briefly extend past the card while streaming with tool calls. Changing Bmacs anchor commits did not fix it in isolation, so get a snapshot or RPC capture from a recording session, such as Gist Orchestrator in bradwell-monorepo, before changing anything.
- Filled decorations can cover the animated cursor despite the cursor-above-decorations contract, because Metal draws the cursor below Core Animation.
- If the region highlight or cursor extends into a response card's bottom padding, put point on the closing newline and toggle only its `line-spacing` overlay in isolated Bmacs. Compare Cocoa and Metal if the renderer is in doubt: Emacs includes the extra spacing in the newline glyph's height on both. For a spacing fix, capture the active selection and cursor at that same point before and after, and verify the outline and pixel scrolling across the boundary. A newline in an overlay string can preserve the apparent gap while preventing pixel scrolling from stopping inside it.
- A card bottom edge crossing into the next prompt has two fixed causes: Mentat measuring through hidden usage rows, and `gpu-decoration-region` putting a region end above window-start at the window top. On an older Bmacs, an edge at the window top when the card ended above it is the latter; compare the requested and drawn `:rect`.
- `gpu-decoration-animate` with `:rect` and `'spring` fails with "Property cannot animate with keyframes".
