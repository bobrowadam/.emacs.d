# Replay late captures or synthetic event fixtures

Ask Bob to enable Capture submenu session RPC recording (reloads Pi). Map local snapshot time
to elapsed offset using filename in mentat-diagnostic-capture-directory. In isolation use
mentat-diagnostic-replay-capture with relative timing or mentat-diagnostic-inspect-capture.
Log redisplay rects near offset.

CAPTURE-RPC-FIXTURE accepts trusted nonempty single-line JSON RPC events in wire order, not
responses or diagnostic lines. No Pi; timings reflect feed only. Capture frame before STOP;
file survives. Use funcall-interactively on replay command inside with-selected-frame
bmacs-glitch--frame to display. Check window-buffer names before/after; isolate replay window
with delete-other-windows there to match wrapping. Re-enable mentat-gpu-cards-mode if needed
and redisplay.
