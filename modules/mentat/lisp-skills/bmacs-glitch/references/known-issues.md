# Known issues

Check reports against these before investigating from scratch.

- Empty-looking buffer: count visible characters (walk invisible changes with invisible-p)
and list invisible overlays. A mentat-peer-fold overlay spanning the whole buffer is a
collapsed peer fold; record evidence, then deleting it restores the view.
- Wrong icon color: inspect the fontified glyph in each view (timestamps keep it in
line-prefix). A row foreground or a colorless font-lock-face can win. If only open views are
wrong, reproduce a warm activation; regenerate labels from the view model on reload.
- Unexplained thin cream outline near the frame bottom, absent from Metal readbacks: no known
source.
- Partly drawn card outline: an interrupted :stroke-end. Take two snapshots a second apart
before calling it stuck.
- Outline briefly past the card while streaming with tools: get a snapshot or RPC capture
first; anchor changes didn't fix it.
- Filled decorations cover the animated cursor: Metal draws it below Core Animation.
- gpu-decoration-animate with :rect and 'spring fails with "Property cannot animate with
keyframes".

Read card-geometry, card-ownership, pending-actions or scroll-jumps for those symptoms.
