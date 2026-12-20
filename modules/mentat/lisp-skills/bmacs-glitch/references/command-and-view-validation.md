# Validate a new Mentat command, menu or view

Edit with :LOAD NIL. Start a fresh MENTAT-INSTANCE with TITLE; use its evaluator, not
EMACS-EVAL. Capture by title for visual checks.
No hand-launched Bmacs or bare screencapture: it shoots Bob's screen.

- Redirect test state. MENTAT-INSTANCE isolates mentat-registry-file; custom harnesses
must too (-Q doesn't).
- Reproduce restart loss on base first: two successive instances, same temp files.
- Build (progn ...) probes from Elisp templates with FORMAT ~S, not printed Lisp forms.
- Compile and finish setup before comparing windows and window-buffer, not edges.
- Save source and view before opening a panel: selection can change current-buffer.
Read (buffer-local-value 'mentat--buffer-details-buffer source) after status events
to verify the open panel updated without manual refresh.
- Advise before invoking: a fixture peer may answer immediately.
- Navigation commands: loop each direction until user-error and record every stop.
A one-step test misses a marker property spanning a whole row, which stops per character.
- Hand-built get_entries fixtures need a parentId chain to leafId; otherwise only the
leaf renders. Prefer REPLAY-HISTORY or CAPTURE-RPC-FIXTURE.
- Use key-binding and execute-kbd-macro. Test hot reload in an open buffer; never bind by hand.
- Minibuffer commands: in minibuffer-with-setup-hook, set unread-command-events to the
full keys (prefix, transient suffix, nested prompt input, RET) so they run in the real
read loop; poll async results with a repeating timer, then queue RET to exit.
- Refresh open tabulated lists; compare format and entry lengths.
- Check logical rows at window-start and point after reflow; verify tail following.
- transient-get-suffix returns a layout list: (plist-get (cdr SUFFIX) :command).

See footers, picker-probes and transcript-input.
