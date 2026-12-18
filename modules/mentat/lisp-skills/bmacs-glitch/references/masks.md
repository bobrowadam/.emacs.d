# Validate animated glyph masks across fonts

If native and drawn positions agree check baseline and spacing using exact captured font and
another. Prefer actual drawn glyph positions and baseline over second layout or global
offset. Start patched bundle Contents/MacOS/Emacs -Q on private socket (helper uses installed
app). Verify capability, native fixture and Mentat replay handle spanning label with visible
sampled rect. Compare fixed-scale crop without shimmer vs full sweep: require highlight,
check spill outside glyphs allowing antialiasing. Before asking Bob to confirm live, compare the
band's fill with the label's drawn foreground: the band paints over text Emacs already drew, so
equal colors hide both the sweep and any misplaced copy, and "no doubling" proves nothing. Read
that foreground from the live buffer (get-char-property and text props at the label, which
carry mentat-muted-face), not from caller code: misreading it blames colors for a geometry bug.
If the live handle exists with contrasting colors but Bob sees no sweep, reproduce the same
props in isolated Bmacs; if it sweeps there, capture Bob's frame (with approval) next. Separate mask creation timing from
redisplay and scroll.
