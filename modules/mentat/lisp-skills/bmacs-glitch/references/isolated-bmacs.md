# Isolated Bmacs

For Mentat, use one evaluator for setup and probes. Pass the session
worktree or an explicit trusted checkout, not the kernel's UIOP:GETCWD.
Replace the example EVALUATE call with the relevant helper or probe:

```lisp
(multiple-value-bind (evaluate stop)
    (bmacs-glitch:mentat-instance (mentat-kernel:session-directory)
                                  :title "Glitch check")
  (unwind-protect
       (funcall evaluate "(emacs-pid)")
    (funcall stop)))
```

For a bare renderer probe without Mentat, create the frame yourself:

```lisp
  (multiple-value-bind (evaluate stop) (bmacs-glitch:isolated-bmacs)
    (unwind-protect
         (progn
           (funcall evaluate
                    "(make-frame '((window-system . ns) (name . \"Glitch check\")))")
           (bmacs-glitch:capture-frame "Glitch check" "/tmp/glitch-check.png"))
      (funcall stop)))
```

The helper runs ~/Applications/Bmacs.app with -Q on a private socket.
Use the returned evaluator, not EMACS-EVAL. Keep new frames non-focusing
(no-accept-focus, no-focus-on-map, z-group below). CAPTURE-FRAME finds
the macOS window number for the isolated daemon's PID and exact title.
It uses screencapture -l, which works when other windows cover the frame.
Bmacs's window-id is not a macOS window number. Screencapture -R captures
whatever is visible in the rectangle, including windows covering the frame.
The daemon inherits the kernel's environment, so to test a startup switch
such as BMACS_CA_DECORATIONS=0 without restarting Bob's Emacs, set it with
sb-posix:setenv before the call and unset it after STOP.
Never install, replace, or restart Bob's Bmacs without approval.

For Metal versus Cocoa comparisons, use a fresh isolated daemon for each
renderer. In the evaluator, `(require 'gpu)` and set
`gpu-enable-on-startup` to `t` for Metal or `nil` for Cocoa **before**
`make-frame`. Verify `(gpu-decoration-supported-p bmacs-glitch--frame)`
returns `t` for Metal and `nil` for Cocoa before feeding events.
`BMACS_CA_DECORATIONS=0` still uses Metal; it is not a Cocoa fallback test.

For a fully private Mentat replay, use the third value from ISOLATED-BMACS
(the private socket directory) as the root for the disposable paths described
in the skill's Isolation section. Before loading Mentat, set up its dependency
load paths from the local Elpaca builds. For Markdown, run this in the
isolated evaluator before loading Mentat. A private `user-emacs-directory`
hides the installed grammars, and the fallback can leave links as plain text.

```elisp
(add-to-list 'treesit-extra-load-path "/Users/bob/.emacs.d/tree-sitter")
(mapcar #'treesit-ready-p '(markdown markdown-inline)) ; expect (t t)
```

Check `mentat-markdown-target` on a rendered link and `face` on inline
code and list markers. Buffer text alone retains Markdown syntax even when
styled. Load `markdown-mode` from Elpaca to test the fallback separately.

Set `bmacs-glitch--worktree` to the selected
checkout and `bmacs-glitch--frame` to the new frame so the replay helpers
can find them. A setup that worked, run in one evaluator call before any
Mentat code loads (DIR is the third value, ROOT the worktree with a
trailing slash):

```elisp
(dolist (v '("HOME" "PI_CODING_AGENT_DIR" "XDG_CONFIG_HOME"
             "XDG_DATA_HOME" "XDG_CACHE_HOME" "XDG_STATE_HOME"))
  (setenv v (expand-file-name (downcase v) DIR))
  (make-directory (getenv v) t))
(setq user-emacs-directory (file-name-as-directory (expand-file-name "emacs" DIR)))
(add-to-list 'treesit-extra-load-path "/Users/bob/.emacs.d/tree-sitter")
(defvar bmacs-glitch--worktree ROOT)
;; ROOT, ROOT/test/ and the Elpaca builds MENTAT-INSTANCE uses:
;; vui consult cape compat modus-themes xterm-color.
(setq load-path (append (list ROOT (concat ROOT "test/") ...) load-path))
(setq mentat-registry-file (expand-file-name "sessions.eld" DIR)
      mentat-pi-program "/usr/bin/false")
(require 'mentat (concat ROOT "mentat.el"))
(setq mentat-waiting-sound nil mentat-error-sound nil
      mentat-inbox-urgent-sound nil)
(defvar bmacs-glitch--frame
  (make-frame '((window-system . ns) (name . TITLE) (width . 110) (height . 52))))
```

Then read back `(getenv "HOME")`, `mentat-registry-file` and
`PI_CODING_AGENT_DIR` and confirm they are under DIR before replaying.
Wrap it in a function that calls STOP on any error. For several replays,
keep one daemon and use a fresh buffer name each time, then STOP at the end. For a revision comparison, load from a clean export when
byte-compiled products may be stale; an old `.elc` can mask the source change.

For freeze-recovery tests, get (emacs-pid) and (expand-file-name
server-name server-socket-dir) from the returned evaluator before
triggering the freeze. Direct the watcher and any follow-up probes to
that exact socket; selecting by process name, CPU use, or the last
attached session can target Bob's Emacs instead. Verify recovery by a
successful round trip on that socket, not by the presence of a backtrace:
a handler can write a trace while the editor remains unresponsive. Use
a fresh daemon for each freeze case so an unrecovered case cannot block
the next one.

A macOS crash report whose responsible process is sbcl and whose Emacs
lived under a second usually comes from an async native-compile worker
that an isolated daemon spawned, not from Bob's Emacs: STOP kills the
daemon and its workers mid-compile.  Confirm it by matching the report's
launch time against job timestamps (ledger:search, JOB-RESULT logs) and
the unified log (log show --predicate 'processID == PID').  A free or
malloc lock abort under a fatal-signal handler in such a worker is
Emacs's orderly shutdown running in the handler, not heap corruption;
check emacs.c's attempt_orderly_shutdown_on_fatal_signal path before
hunting a double free.
