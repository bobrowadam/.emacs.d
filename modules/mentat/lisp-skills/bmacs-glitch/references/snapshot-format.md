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
If alignment varies by font, build the mask from the glyphs, positions, and
baseline Bmacs actually draws at the text anchor. Keep the compositor's
animated sweep, but avoid having it lay out the string a second time:
independent layout can disagree on spacing and fallback as well as baseline.

To test a native mask change, build the patched Bmacs and start that bundle's
`Contents/MacOS/Emacs` with `-Q` on a private daemon socket; the default
isolated helper uses the installed app. On the test frame, verify the new
capability and then check both callers: the native fixture should accept the
anchor, and the real Mentat replay should create a handle whose anchor spans
the label and whose sampled rect is visible after redisplay. An accepted
native anchor alone does not prove Mentat used it.

To replay transient activity, keep VUI's normal render delay; a batch
fixture that binds `vui-render-delay` to nil can leave the label unrendered.
Display the conversation in the isolated frame before feeding events, call
`(vui-flush-sync)`, refresh the activity, and force redisplay. Check that
the label exists before diagnosing a missing decoration.

For each font, capture
the same isolated window once without shimmer and then across a full sweep.
Within the label crop, compare brightened pixels to the unanimated glyphs:
require a visible highlight, then check for brightening outside the glyphs.
Keep the scale and crop fixed and allow for antialiased edges. If measuring a
cached mask, report bitmap creation separately from a redisplay or scroll
update; a mask microbenchmark does not measure either of those paths.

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
after. To test scrolling itself, put window point on the label, call
`set-window-start` with the label position, then `force-window-update` on
that window and `(redisplay t)`. Verify `window-start` and the anchor's
visible Y actually changed before checking the mark; redisplay can undo a
requested scroll.

## Outlines and rails

For decorations with no text to match, use `:drawn-rows` (row tops Emacs last drew) and `:rows` (visible rows as `(START MEASURED-Y)`, measured by `gpu-decoration-region`). A `MEASURED-Y` not in `:drawn-rows` is mismeasured; a `:rect` that disagrees with correct `MEASURED-Y` values is stale. `:drawn-rows` is nil when Emacs was busy; then compare with the screen image.

## Coordinates

Coordinates are logical pixels from the top-left of the frame's content. Multiply by `:scale` for image pixels. The Metal image starts at the content origin; the screen image starts at the outer frame, offset by the title bar height (the difference in image heights).
