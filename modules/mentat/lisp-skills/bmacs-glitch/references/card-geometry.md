# Diagnose card padding, edges and stray rules

- Region or cursor in bottom padding: replay through the selected row including custom
receipts. Compare (get-char-property POS 'line-spacing WINDOW) at the closing newline and
next row; omitting WINDOW misses chrome overlays. Toggle only that overlay in isolation.
Prefer spacing on a real blank buffer row so pixel scrolling can stop there. Verify with the
real C-p/C-n bindings both ways and small pixel-scroll steps resting inside the spacer; a
screenshot can't tell.
- Bottom edge crossing the next prompt: fixed causes were measuring hidden usage rows and
gpu-decoration-region ending above window-start. On old Bmacs compare requested and drawn
:rect.
- Stray rule below a tool group: match its rectangle and anchor in state.eld. Compare history
reopening with a live-shaped feed (see history-replay). Expand the job with RET; the job can
own the answer. Removing the rule must keep spacing and ownership. Use an ordinary
tool-to-answer reply as a positive control.
