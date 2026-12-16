# Check live Elisp and service startup

Probe changed values or new symbols via EMACS-EVAL, not SYMBOL-FILE. Init reload skips loaded
bob-mentat.el; verify and reload ~/.emacs.d/modules/mentat/bob-mentat.el if stale. Reload
won't remove deleted hooks/advice, refresh DEFFACE or update creation-only settings. Check
diff and live state; remove stale registrations, set face attributes clearing theme overrides
and update existing objects as authorized. Report remaining restart needs. Verify affected
saved entries without changing Bob's view.

Before cleanup confirm kernel package and live service thread, Emacs mode or hook armed. If
startup is missing keep the session to fix and verify it. Read live skill docs after merging;
check escaped backslashes.
