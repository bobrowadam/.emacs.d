# Start and verify a private Bmacs daemon

Read isolation-policy first. MENTAT-INSTANCE takes trusted session directory, not
UIOP:GETCWD. Bind evaluator and stop; unwind-protect STOP on all exits. ISOLATED-BMACS third
value is private socket directory for disposable paths. Before loading mentat.el set
bmacs-glitch--worktree, root/test and Elpaca dependency paths, treesit-extra-load-path
/Users/bob/.emacs.d/tree-sitter. Verify both Markdown grammars, link targets and faces, not
text. Silence waiting, urgent and error sounds. Bind bmacs-glitch--frame. Use clean export if
stale bytecode possible.

CAPTURE-FRAME uses daemon PID and exact title, not window-id or region. Compare fresh frames
with gpu-enable-on-startup set before creation; confirm gpu-decoration-supported-p. CA off is
still Metal. For freezes record PID and absolute socket before each fresh case. Probe
recovery only via successful round trip there, never process heuristics. For crashes read
native-crashes.md.
