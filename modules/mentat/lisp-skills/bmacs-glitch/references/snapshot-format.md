# Snapshot format

A snapshot directory holds `README.txt`, `frame-N-screen.png`, `frame-N-metal.png` and `state.eld`. Start with `README.txt`.

- `frame-N-screen.png`: the visible pixels, captured first, including the title bar and anything overlaid on the frame. This is what Bob saw.
- `frame-N-metal.png`: the Metal texture readback (text, faces and cursor), without Core Animation decorations.
- `state.eld`: time, `last-command`, child frames, and per-frame geometry, scale, windows (edges, start, end, point, cursor) and decorations. `:tracked` lists Lisp decorations with their owner buffer, requested `:properties` and sampled `:native` state. `:untracked` lists native decorations Lisp lost track of.

## Text decorations

Each window's `:text-decorations` places decorations that repeat text, such as Mentat's shimmering activity label, on that text.

- `:row-y` is where Emacs laid the text out.
- `:region-rect` is what `gpu-decoration-region` measures at snapshot time.
- `:sent-rect` is the last rect sent.

If `:sent-rect` disagrees with a matching `:row-y` and `:region-rect`, it is stale. If `:region-rect` disagrees with `:row-y`, it is mismeasured; `:context` gives the layout properties to replay.

If the label is doubled only on screen but the sent, native, and drawn row
coordinates agree, check text-mask baseline and font metrics rather than
the row anchor. Reproduce with the exact captured font and size, and
compare against another font before changing a global baseline offset.

## Check whether a decoration follows its text

In isolated Bmacs, redisplay and sample the affected mark itself and its
text anchor. Get the anchor's frame-relative Y by adding the top edge from
`window-inside-pixel-edges` to the Y from `pos-visible-in-window-p` with
PARTIALLY non-nil. Read the mark's actual Y from the rect in the first
value of the list returned by `gpu--decoration-state`, not the last rect
Lisp sent.

To isolate native anchoring, disable the decoration owner's redisplay and
scroll sync callbacks in the fixture buffer, then insert visible lines
above the anchor and redisplay. Find the same anchor at its new buffer
position and sample both again. Require the text to stay visible and its
Y to change, then compare the mark's offset from its anchor before and
after. A scroll that redisplay undoes can otherwise make a fixed-position
mark look correct.

## Outlines and rails

For decorations with no text to match, use `:drawn-rows` (row tops Emacs last drew) and `:rows` (visible rows as `(START MEASURED-Y)`, measured by `gpu-decoration-region`). A `MEASURED-Y` not in `:drawn-rows` is mismeasured; a `:rect` that disagrees with correct `MEASURED-Y` values is stale. `:drawn-rows` is nil when Emacs was busy; then compare with the screen image.

## Coordinates

Coordinates are logical pixels from the top-left of the frame's content. Multiply by `:scale` for image pixels. The Metal image starts at the content origin; the screen image starts at the outer frame, offset by the title bar height (the difference in image heights).
