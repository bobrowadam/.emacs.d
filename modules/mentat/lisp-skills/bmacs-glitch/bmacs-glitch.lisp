(defpackage #:bmacs-glitch
  (:use #:cl)
  (:export #:replay-history #:isolated-bmacs #:capture-frame #:mentat-instance #:run-ert #:capture-rpc-fixture)
  (:documentation "Investigate Bmacs/Mentat UI issues. Ask before inspecting or capturing Bob's active Emacs
visually. Never select, scroll, switch or raise. Read settings via gpu-animation-status or
variables, never no-arg setters (they disable effects). Check owner displayed before
interpreting missing decorations.

Start with known-issues. For captures ask if still visible; read triage and
snapshot-format. Late captures need rpc-capture. Read pauses before profiling. Use actual
saved entries via history-replay; test named bindings via command-and-view-validation.
Measure drawn state after redisplay via visual-comparison.

Validate new commands in MENTAT-INSTANCE and shoot with CAPTURE-FRAME, never a hand-run
`Emacs -Q` plus screencapture: frame window-id isn't a macOS window id, so it shoots Bob's
screen. Read isolation-policy and isolated-bmacs before daemon work. Trusted inputs only. Use
returned evaluator, not EMACS-EVAL. Keep frames nonfocusing and always STOP. Compare fresh
instances at fix and integration tips; distinguish live code. Never install, replace or
restart without approval."))
