# Validate a new Mentat command, menu or view

Edit worktree Elisp with :LOAD NIL and start a fresh MENTAT-INSTANCE with TITLE. Send probes
to its returned evaluator, not EMACS-EVAL. Capture the frame by title when appearance matters.

- MENTAT-INSTANCE sets a disposable mentat-registry-file; custom harnesses must too. -Q and a
private socket don't isolate it. Redirect other state the test touches.
- For restart persistence, run two instances in turn on the same temp files; reproduce the
loss on base first.
- Wrap probes in (progn ...). Build them as Elisp string templates filled with FORMAT ~S,
never printed Lisp forms.
- Finish setup, including compilation, before a window baseline. Compare window objects and
window-buffer, not edges.
- Record transient state with advice set before the command; a fixture peer can answer first.
- Resolve bindings with key-binding, press with execute-kbd-macro. For hot activation, reload
changed modules into an open buffer; never set keys by hand.
- After a column change, refresh an open tabulated list and compare its format with entry
lengths.
- After a reflow, check logical rows at window-start and point; keep following the tail.
- transient-get-suffix returns a layout list: (plist-get (cdr SUFFIX) :command).

See footers, picker-probes and transcript-input.
