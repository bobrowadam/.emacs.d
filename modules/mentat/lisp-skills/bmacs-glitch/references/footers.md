# Check Mentat footers and their indicators

Split the isolated frame equally between view and session-attached conversation. Use a
disposable mentat-session-filters-file. Enable footers, (mentat--footer-reconcile),
(redisplay t). Compare window-total-height of (cadr (assq w mentat--footer-pairs))
for each main window w. Verify window-mode-line-height 0 and window parameter
mode-line-format none. Capture both; disable and check mode lines return independently.

Check group visibility (mentat--buffer-mode-line-elements) and status first, e.g.
(mentat-extension-status "mentat-voice"). If history replay lacks the meter, let-bind
mentat--buffer-context-tokens and mentat--buffer-context-window from live state in the
fixture. Inspect a row from (mentat--footer-lines w) with (get-text-property i 'help-echo
row); omitting row probes the transcript instead.

For immediate updates, deliver each event and read buffer-string in (nth 2 (assq w
mentat--footer-pairs)) in one call, without timers or recomputing rows. Check preview,
confirmation without double counting and last-item removal.

Misplaced mode-line gears or spinners: windows without a footer pair place
them by logical text width (mentat-animation--mode-line-place, called with
the window's buffer current). If the Metal readback shows the empty
placeholder elsewhere, suspect bidi reordering: right-to-left text pulls
following neutrals and numbers into its run. Find the drawn x by scanning
(posn-string (posn-at-x-y x (+ (window-body-height w t) half-mode-line) w t))
for the placeholder property and compare. Prove a fix by redefining the old
function through the evaluator and rerunning the test in the same instance.
