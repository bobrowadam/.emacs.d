# Check Mentat footers and their indicators

1. Split the isolated frame before enabling footers; show the view and a session-attached
conversation at equal widths. Point mentat-session-filters-file at a disposable path.
2. Enable, run (mentat--footer-reconcile) and (redisplay t). Per main window find (cadr (assq
w mentat--footer-pairs)); compare footer window-total-height. Main windows need
window-mode-line-height 0 and window parameter mode-line-format none; the buffer variable
alone proves nothing.
3. Capture both in one frame. Toggle off and check the original mode line returns without
disturbing the other window.

For a missing indicator, check buffer-local status and element visibility before the
producer. Voice: (mentat-extension-status "mentat-voice") and
mentat--buffer-mode-line-elements; a group toggle can hide valid status.

For immediate updates, save the footer buffer from (nth 2 (assq (selected-window)
mentat--footer-pairs)). In one evaluator call, deliver each event and read its buffer-string
at once; don't wait for timers or recompute lines. For optimistic counts, check preview,
confirmation without double counting and removal of the last item.
