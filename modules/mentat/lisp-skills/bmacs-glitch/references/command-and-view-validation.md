# Validate a new Mentat command, menu or view

Edit worktree Elisp with :LOAD NIL and start a fresh MENTAT-INSTANCE
with TITLE. Send all probes to its returned evaluator, not EMACS-EVAL.
Capture the frame by that title when appearance matters beyond state.

To compare a view's footer with a conversation footer:

1. Split the isolated frame side by side before enabling either footer.
   Show the view and a conversation at equal widths. For the Sessions list,
   set `mentat-session-filters-file` to a disposable path before loading
   Mentat. Use a conversation with a session attached, since the dashboard
   excludes unattached views. Include a cache warning to check its face.
2. Enable the footers, run `(mentat--footer-reconcile)` and `(redisplay t)`.
   For each main window `w`, find `(cadr (assq w mentat--footer-pairs))`.
   Compare the footer windows' `window-total-height`. Check that both main
   windows have `(window-mode-line-height w)` zero and `(window-parameter w
   'mode-line-format)` equal to `none`. The buffer's `mode-line-format`
   alone cannot tell you whether the window displays it.
3. Capture both views in one frame. Compare padding, alignment and warning
   colors. Toggle the footer off and check that the original mode line
   returns without disturbing the other window.

For a missing Mentat footer indicator, check the affected conversation's
buffer-local status and element visibility before debugging its producer
or the renderer. For voice, inspect (mentat-extension-status "mentat-voice")
and mentat--buffer-mode-line-elements without selecting the buffer. A valid
status can be hidden by its group toggle; keep that toggle setting in the
isolated reproduction.

To test immediate footer updates, display the isolated conversation, enable
`(mentat-footer-mode 1)` and run `(mentat--footer-reconcile)` once. Save
`(nth 2 (assq (selected-window) mentat--footer-pairs))` as the footer buffer.
In one evaluator call, deliver each event and read `(with-current-buffer
footer (buffer-string))` immediately afterward. Don't wait for a timer or
recompute `mentat--footer-lines`: either can hide a missed refresh. For
optimistic counts, check the preview, confirmation without double counting,
and removal of the last item. With a nonzero count, use `c d v` and the
item's suffix twice to verify that hiding and restoring it changes the row.

For an empty picker, identify the live command before tracing candidate
code: use (active-minibuffer-window), then WITH-CURRENT-BUFFER on its
window-buffer to read (minibuffer-prompt), (minibuffer-contents-no-properties),
and, if bound, vertico--total. Similar pickers can have different candidate
policies: opening a Mentat session, choosing an Inbox recipient, and attaching
a session reference in the composer are separate paths. From the origin
buffer, count eligible entries and entries passing the picker's predicate
at blank input, without opening or previewing anything. Report those counts
as a data-path check, not as proof of what was displayed. If the picker has
closed, ask for its prompt label and query or use the isolated picker
procedure in this reference; do not infer the command from the originating buffer alone.

For an unexpected session filter label, trace candidate eligibility separately
from label matching. Check the caller's bindings, not just the global defaults.
For the Inbox recipient picker, compare (mentat--open-filter-name nil nil nil :any)
with the displayed name and inspect its entry in mentat--open-filters. The picker
ignores grouping, so a grouping-only saved filter can name an empty rule set
without restricting the eligible recipients.

- MENTAT-INSTANCE sets and verifies a disposable mentat-registry-file.
  With a custom harness, set it to a fresh temporary path before loading
  Mentat and verify it before creating sessions. A private socket and -Q
  do not isolate the live registry. Redirect other on-disk state the test
  exercises, such as mentat-learning-pending-directory, to temporary paths.
- To check that state survives an Emacs restart, run two MENTAT-INSTANCEs
  in turn against the same temp state files: change state in the first,
  STOP it, then read the state in the second. Run the same sequence on a
  detached base worktree first to confirm it reproduces the loss; a
  single instance cannot show load-order or save-on-exit races.
- Separate setup and probes. Return observable state from each EVALUATE;
  wrap forms in (progn ...) since emacsclient reads only the first form.
  Calls need not preserve the current buffer. Use (with-current-buffer
  BUFFER ...) for state, or (with-selected-frame bmacs-glitch--frame
  (switch-to-buffer BUFFER) ... (redisplay t)) for isolated keys and shots.
- If -Q shows fallback text instead of icons, add the icon package's
  Elpaca build directory to load-path and require it before rendering.
- Write each probe as an Elisp string template and insert values with
  FORMAT ~S. Splicing text by string substitution mangles quoting, and
  printing a quoted Lisp form with ~S upcases its symbols, so Emacs sees
  WITH-CURRENT-BUFFER.
- Finish fixture setup (including byte-compilation) before recording a
  window baseline. To check that an action did not split a window or
  replace its buffer, compare the window objects from `window-list' and
  their `window-buffer' values before and after. Use `window-edges' only
  when testing geometry: echo-area messages can resize the same window,
  and compiler warnings during setup can open *Compile-Log*.
- Record transient state, such as a spinner that starts and stops within
  one turn, with advice set before the command, then assert after
  awaiting the reply. A fixture Pi peer can answer before the command
  returns, and an idle-only prompt only renders on Pi's echo, so checking
  state right after the command races the turn.
- For a changed binding, resolve it with (key-binding (kbd KEY)) in the
  intended buffer, then press it with (execute-kbd-macro (kbd KEY)) in
  the isolated frame. Calling the command directly skips the command
  loop and can miss viewport changes from post-command-hook. To check hot
  activation, open the buffer under the old worktree, load the new
  worktree's mentat-reload.el, and call mentat-load-changed-modules with
  the changed module paths before checking the same buffer again. Do not
  set the key by hand: reloading a defvar-keymap can leave the old map in
  use, and a manual override hides that failure.
- In a disposable transcript, try (insert ?x) inside ordinary prose without
  inhibiting hooks or read-only checks. Expect text-read-only even when
  buffer-read-only and the read-only property are nil: widget-before-change
  rejects edits outside fields. Use a fresh view for each insertion probe,
  including inside a Markdown link. Catching the first error removes the
  guard until widget-add-change runs after the command, so a second insert
  in the same probe can succeed. Test link activation separately: intercept
  browse-url, press RET on the button and check the exact target.
- For transcript buttons, redisplay before locating the label. Following
  the tail can move point during redisplay. Check (button-at (point))
  before resolving RET. To exercise the mouse binding in the isolated
  frame, use a visible button and dispatch a synthetic click:
    (let* ((event (list 'mouse-2 (posn-at-point)))
           (last-input-event event))
      (command-execute (key-binding [mouse-2]) nil (vector event)))
  For a minibuffer answer, bind unread-command-events to the answer's
  character list followed by 13. Intercept the outbound prompt, replay
  its wire text with the original reply through get_entries, and check
  the restored controls. A direct callback skips input and replay.
- For changed tabulated-list columns, keep a populated buffer open across
  that same reload and refresh it through the real command. Compare its
  buffer-local tabulated-list-format with the entry vector lengths: the
  new row producer can run while the existing buffer keeps its old schema.
  Opening a fresh buffer only verifies initialization.
- For initial picker order, seed entries whose priorities conflict (e.g.,
  an older focused session and a newer ordinary one). Enable Vertico in
  the isolated frame. Wrap the real picker invocation in `(catch 'sample ...)`
  and append this probe to a dynamically bound `minibuffer-setup-hook` so
  Vertico initializes first:

  ```elisp
  (lambda ()
    (vertico--exhibit)
    (throw 'sample (list (minibuffer-prompt)
                         (mapcar #'substring-no-properties vertico--candidates))))
  ```

  This returns the frontend order without selecting a candidate. Check
  typed queries separately using the post-command procedure below: a
  display sort function can rerank matches after filtering.
- For missing picker candidates, seed eligible entries and match the
  live completion styles, frontend, and active scope. Run the actual
  command in the isolated frame: install a minibuffer-setup-hook that
  schedules a one-shot timer to record the initial state and enqueue
  input through unread-command-events. Use a buffer-local post-command-hook
  to recognize a no-match query and then cleared input; record each state
  after the frontend updates and exit with abort-recursive-edit. With
  Vertico, compare vertico--total and its candidate overlay to distinguish
  an empty result from an empty display. Clear search text and filter
  rules separately: a blank input can still have an active scope.
- If the key reflows the transcript, redisplay and check the reader's
  logical rows at window-start and point, not their numeric positions.
  Also cycle at the live tail and feed another streamed update: a redraw
  can look anchored yet disable following if a command hook mistakes it
  for manual scrolling.
- Open a transient by calling its key's binding interactively, capture
  the frame, then press a suffix with execute-kbd-macro.
  transient-get-suffix returns a layout list, not an object, so read
  its command with (plist-get (cdr SUFFIX) :command), not oref.

## GPU errors during buffer switches

1. In `MENTAT-INSTANCE`, show the target conversation in two frames.
   Keep it visible in the second frame so Mentat does not stop its
   animations when the first switches away. In the first frame, run
   `(mentat--buffer-set-activity view "Working")`, `(redisplay t)` and
   `(mentat--buffer-refresh-activity view)`. Run
   `(mentat-animation--native-redisplay (selected-window))` and record the
   label's handle for that window from `:handles` in `mentat-animation--native`.
2. In one evaluator call, switch the first window to the origin, run
   `(gpu--decoration-window-change (selected-frame))` and activate the
   session button back to the target. This forces pruning before another
   redisplay can refresh the cache. Stub registry lookup and
   `mentat--open-entry-for-visit` for fixtures, not the display path.
3. Trace `gpu-decoration-anchor` with temporary `:before` advice. Record
   `(mapcar #'cadr (backtrace-frames))`, the handle ID and both frames.
   A nil `gpu--decoration-id` means Bmacs released the handle even if the
   window now shows its owner again. Check `window-scroll-functions`:
   `switch-to-buffer` runs them before the navigation command returns.
4. Verify the command returns normally, the window shows the target and
   the replacement handle has a live ID. Repeat with the anchor forced to
   signal. Check navigation still completes without the decoration. The
   window can already show the target when the command aborts.

## Transcript jumps and xref returns

1. Trace the binding through button dispatch to the actual visit. Check
   which buffer and window are current at `xref-push-marker-stack`: a
   picker or sidebar can change the origin before a shared opener runs.
2. In isolated Bmacs, use a replay or populate a synthetic transcript with
   `(vui-stream-append (mentat--buffer-stream view) (vui-text text))`, then
   `(vui-flush-sync)` and `(redisplay t)`. Use the stream for updates while
   away too. A sidebar or split can trigger a width-dependent rerender that
   erases text inserted directly into the buffer. Verify the original reply
   still exists before diagnosing a lost position.
   Start partway through an earlier reply. Record
   selected window, buffer, point, `window-start`, `(window-vscroll nil t)`
   and per-window follow state. Exercise same- and other-window visits
   separately. Check the top marker's buffer and position rather than just
   stack growth: xref coalesces equal markers. A disclosure, temporary
   preview or external browser launch should leave history unchanged.
3. Run `(execute-kbd-macro (kbd "M-,"))`, then compare the recorded state
   after redisplay. If it differs, inspect point on entry to and exit from
   `xref-after-return-hook`, then after follow repair. Xref saves a point
   marker, not the viewport; correct marker placement alone proves neither
   the final point nor the scroll position.
4. Test back and forward separately with output arriving while away, both
   for a paused reader and an active follower. Both directions run the same
   return hook, but a forward test does not establish back behavior. For
   Mentat jumps, expect readers to recover point and viewport with follow
   suspended, and followers to reach the new end with follow still active.

## Prompt delivery from a picker

1. Enable Vertico in the isolated frame. Use a fresh conversation per
   case with a ready session and one recorded user entry. For a busy
   turn, set `mentat--session-active-prompt` on the session. Changing
   the displayed status alone does not exercise the active request path.
2. Stub `mentat--rpc-call` to capture the command and return a request ID.
   Drive both minibuffers in one macro. For a saved prompt named `walk`
   with a `$1` placeholder, use
   `(execute-kbd-macro (kbd "; w a l S-<return> t e s t s RET"))`.
   Check the expanded `message` and the delivery chosen in the first
   minibuffer. To exercise the race, start the turn during argument entry.
3. Inspect `mentat--buffer-queued-submissions` and `mentat--buffer-entries`
   before acknowledging the request. An idle send adds a transcript entry
   without queueing. A busy send adds a queued submission. Check the RPC
   `streamingBehavior` for `steer` or `followUp` only after distinguishing
   those paths. An idle prompt can also specify `steer` in case Pi starts
   work before it receives the request.

## Embark actions in a picker

1. Check the live launch key, `embark-act` binding, `embark-prompter`,
   `embark-quit-after-action`, completion styles and loaded integrations
   read-only. In isolated graphical Bmacs, reproduce those settings including
   Vertico and `embark-consult` when active. Seed a disposable conversation
   with a draft. Intercept submission, not the picker or file visit.
2. Queue keys in the isolated command loop from a timer, for example
   `(setq unread-command-events (listify-key-sequence
   (vconcat (kbd ";") name (kbd "C-. v"))))` for Quick Actions. Test both
   filtered input and moving to a candidate with `C-n`. For delayed help,
   omit the final `v`; before `embark-keymap-prompter` reads a key, schedule
   a timer beyond `embark-mixed-indicator-delay` to inspect the text in
   `embark--verbose-indicator-buffer` and enqueue `(list ?v)`. Compare the
   advertised key with `keymap-lookup` on the map passed to the prompter.
3. Trace `embark--act` in the fixture to compare the original candidate,
   transformed target and chosen action. Check the actual `buffer-file-name`
   and minibuffer depth on a later timer: Embark can quit the minibuffer
   before dispatching, so observing a quit alone does not establish failure.
   Verify the expected file for each scope, unchanged draft, no submission,
   and ordinary `RET` dispatch on a built-in. If only the isolated case
   works, ask for the selected candidate, menu after the action key and
   resulting message rather than guessing at a fix.

## Nested composer pickers

1. In the isolated frame, bind a spare key in the fixture buffer to a
   wrapper that calls the real composer reader. Stub discovery or transport,
   not the picker. For Markdown composer bugs, check that `treesit-ready-p`
   succeeds for both `markdown` and `markdown-inline` and that the composer
   actually enters `mentat-prompt-mode`; the fallback can miss refontification.
2. Schedule the probe with `run-at-time` so the evaluator returns before
   entering the recursive minibuffers. In the probe, drive both levels with
   one `execute-kbd-macro`, for example
   `(vconcat (kbd "<f8> C-c C-s") candidate (kbd "RET C-c C-m"))` for the
   skill picker. Mark the outer buffer with a buffer-local flag in `:after`
   advice on the picker, then sample from a late local `post-command-hook`.
   Do not key the sample on `this-command`: the recursive picker can replace
   it. Let normal layout run before measuring or capturing; calling layout
   in the probe can hide a missing redraw. For a screenshot, redisplay,
   signal readiness through a disposable file, and wait with a bounded
   `accept-process-output` loop so `capture-frame` can request redisplay.
3. Sample at input start with point on the first visible character, and
   inline with surrounding text. Compare `get-char-property` with
   `get-text-property` to distinguish overlay display from properties
   copied into submitted strings. Keep composer-only replacements in
   overlays when the same prompt text renders live and after reopening;
   buffer text properties can leak into only the live transcript. Intercept
   `mentat--buffer-submit-wire` after the normal submission path has built
   the wire text and compare it against the baseline, including any attached
   instructions; the visible label alone says nothing about what Pi receives.

For a view that correlates a Pi result with a pending command, use an
ERT fixture that invokes the command with an intercepted send. Build the
reply from the emitted request ID and feed its JSONL through the normal
RPC event handler with the originating session. Check that a reply from
another session leaves the request pending before sending the matching
reply. Inspect the resulting view and activate its action with the next
outbound call stubbed. Run that test in isolated Bmacs; replaying a result
alone cannot establish the pending request or verify its routing.
