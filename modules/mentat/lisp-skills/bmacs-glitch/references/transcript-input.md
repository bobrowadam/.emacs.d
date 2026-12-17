# Probe transcript edits, buttons and nested composers

- Insertion: in a fresh view per case, (insert ?x) in prose should signal text-read-only from
widget-before-change. A caught error removes the guard until after the command.
- Buttons: redisplay first, check (button-at (point)), intercept browse-url and check the
exact target. For mouse-2, command-execute its binding with a synthetic event from
(posn-at-point).
- Minibuffer answers: bind unread-command-events; then replay the wire text through
get_entries and check restored controls.
- Pending-command views: in an ERT fixture, feed the reply via the normal RPC handler. A
reply from another session must leave the request pending.
- Nested composers: schedule the probe with run-at-time, drive both levels in one macro, and
sample from a late local post-command-hook (this-command may be replaced). Don't call layout
in the probe. Compare get-char-property with get-text-property, and intercept
mentat--buffer-submit-wire for the actual wire text.
- Xref returns: check the origin at xref-push-marker-stack. Populate via vui-stream-append,
not direct inserts. Record point, window-start, vscroll and follow state; test back and
forward separately with output arriving while away.
- GPU errors on buffer switch: keep the target visible in a second frame, force pruning with
gpu--decoration-window-change in the same call, and trace gpu-decoration-anchor. Navigation
must still complete if the anchor signals.
