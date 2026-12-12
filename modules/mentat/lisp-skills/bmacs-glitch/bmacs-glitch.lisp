(defpackage #:bmacs-glitch
  (:use #:cl)
  (:export #:replay-history #:isolated-bmacs #:capture-frame #:mentat-instance #:run-ert #:capture-rpc-fixture)
  (:documentation "Investigate visual and scrolling glitches in Bmacs or Mentat. Use this skill
when Bob reports a glitch, sends a screenshot or video, or gives a
/tmp/gpu-glitch/ capture path. For a scroll recording, start with the video
procedure under Scroll jumps and stalls in references/known-issues.md.

Background

Bmacs is Bob's macOS Emacs build with a Metal renderer. Source is
/Users/bob/source/emacs, with feature worktrees under .worktrees/; the
installed app is ~/Applications/Bmacs.app. Metal draws text, faces, and the
cursor. Decorations from the gpu-decoration-* API (lisp/gpu.el, src/mtlfns.m,
src/mtlterm.m) are Core Animation layers above Metal unless
BMACS_CA_DECORATIONS=0 selects the older Metal-only path. Mentat draws
response and tool cards, dividers, check marks, spinners, and code blocks
with decorations in mentat-gpu-cards.el, mentat-gpu-marks.el,
mentat-gpu-code.el, and mentat-animation.el in /Users/bob/source/mentat.

Read a snapshot

Bob takes a snapshot with C in a Mentat conversation or from the Capture
submenu of mentat-menu; it puts a paste-ready handoff linking the snapshot
directory on the kill ring. Start with README.txt, frame-N-screen.png
(what Bob saw), frame-N-metal.png (Metal only, no decorations) and
state.eld. For state.eld's fields and coordinates, and how to tell stale
from mismeasured rects, read references/snapshot-format.md in this skill's
directory, ~/.emacs.d/modules/mentat/lisp-skills/bmacs-glitch/.

Late snapshots and RPC captures

A snapshot taken after the glitch ends shows only correct state, and some
glitches last half a second. Ask whether the glitch was still visible when
Bob took the snapshot. If not, use the snapshot's time to find the moment
in the session's RPC capture.

Ask Bob to turn on session RPC recording from the Capture submenu; it
reloads the session so Pi starts the recorder. Captures are JSONL files in
mentat-diagnostic-capture-directory.

Records have an elapsed offset from capture start; the file name gives the
start time. Map snapshot local time to that offset. Replay without Pi using
mentat-diagnostic-replay-capture (relative timing keeps recorded gaps), or
step through with mentat-diagnostic-inspect-capture. Replay in an isolated
Bmacs and log decoration rects on each redisplay around the offset.

Locate the glitch

- Raw structured Markdown instead of a compact prompt: compare the live
  buffer text with the exact saved user message before debugging layout.
  Check the display classifier against that payload, including its leading
  whitespace and optional headings. Replay the actual entry as described
  below, then reproduce the composer send if the payload's origin is unclear;
  starting from a hand-built canonical payload can hide the failing variant.
  For a display-only fix, verify that the text sent to Pi is unchanged.
- Raw JSON instead of a questions card: check the exact saved assistant
  reply against (doc 'questions), including the fence and object-per-line
  shape. Unsupported input may be ordinary Markdown, not a GPU glitch.
  If the payload is valid, replay the saved entry; if invalid, use
  (doc 'instruction-audit) to trace what guidance that turn received.
- For icon colors or missing live markers see references/known-issues.md.
- In screen and Metal: Look at faces, display properties, window layout,
  and the Metal renderer.
- Screen only, matching a :tracked rect: Compare :properties with the image
  and find the constructor by owner and shape (e.g., rounded-rectangle
  outlines are Mentat cards).
- Screen only, no matching rect: Check :untracked, visible child frames
  such as Corfu, and other macOS windows or overlays.

After redisplay, get rect, opacity, and active track flags with
(gpu--decoration-state (gpu--decoration-id HANDLE) FRAME) when the ID is
non-nil. Pass the native ID, not the Lisp handle. This samples drawn state
rather than the properties last sent. It does not report keyframe progress such as
:stroke-end tracing. One snapshot cannot distinguish an animation caught
mid-flight from a stuck one. Ask for two snapshots about a second apart;
an unchanged partial decoration is stuck. Running Mentat cards trace for
0.5 s; scrolling a card back into view recreates it.

Check live state

First check whether the owner buffer is displayed. Mentat removes a buffer's
decorations when no window shows it. Read-only probes of gpu--decorations,
window geometry, and buffer properties are fine. Read GPU settings with
(gpu-animation-status) or variables such as gpu-animations-enabled, never
by calling a setter such as gpu-animations or gpu-scroll-effect with no
argument: its optional argument defaults to nil and turns the feature off
in Bob's Emacs. Ask before capturing or
visually inspecting Bob's active Emacs. Never switch or scroll his buffers,
select windows, or bring Emacs forward.

If a report matches a known bug with a fix, distinguish the fix branch,
the integration branch, and the code loaded in Bob's Emacs. Replay the
same case on both branches in fresh MENTAT-INSTANCEs. When the live file
path is ambiguous, compare a small read-only behavioral probe with the two
replays; SYMBOL-FILE can name a file rebuilt since Emacs loaded it.

For a missing Mentat footer indicator, check the affected conversation's
buffer-local status and element visibility before debugging its producer
or the renderer. For voice, inspect (mentat-extension-status \"mentat-voice\")
and mentat--buffer-mode-line-elements without selecting the buffer. A valid
status can be hidden by its group toggle; keep that toggle setting in the
isolated reproduction.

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
procedure below; do not infer the command from the originating buffer alone.

Read a CPU profile for pauses

For an existing profiler report, read the saved data without expanding the
live buffer: use WITH-CURRENT-BUFFER, then PROFILER-PROFILE-LOG on
PROFILER-REPORT-PROFILE. Build both caller and leaf views with
PROFILER-CALLTREE-BUILD (normal and :REVERSE T), and return names and
counts for hot branches, not the tree objects, which link back to parents.
Convert each entry inside Emacs: SYMBOL-NAME for a symbol and a fixed
placeholder for anything else. Entries can be closures, and printing one
dumps its captured data, which can hang Bob's Emacs. Keep a new profile's
tree in a global variable before summarizing it, so a timed-out read can
be retried without profiling again.
Inspect calls below COMMAND-EXECUTE and REDISPLAY_INTERNAL before assigning
blame: a prompt minibuffer can process RPC updates, and redisplay hooks
can do buffer work or geometry measurement rather than GPU drawing. Treat
mixed CPU samples as leads, not freeze durations. To measure the pauses
themselves, run a repeating 0.05 s timer beside the profiler that logs
the time and length of every gap over 200 ms between its ticks.
Profile Bob's Emacs in a bounded window. Check profiler-running-p first
and do not replace a run already in progress. Start the CPU profiler and
gap timer, and in the same Emacs evaluation arm a one-shot run-at-time
callback to stop both after about 95 s. Stop both after about 90 s from
the kernel job's unwind-protect cleanup; make the cleanup idempotent and
cancel the backup timer when it succeeds so it cannot stop a later run.
The Emacs-side timer still stops profiling if the kernel disconnects; long
runs have coincided with the stuck signal-handler threads described below.

Pauses of nearly identical length, such as about one second each, point
to a wait that hits a timeout, which the Lisp profiler cannot show. Sample
Bmacs's native stacks read-only with sample PID 10 -file FILE, taking PID
from (emacs-pid), and search FILE for the heaviest blocking frames, such
as semaphore waits, nextDrawable or waitUntilScheduled. Then read the
Bmacs source at the frames' file and line to find the caller. Before
blaming that wait, read the sample's other threads and per-thread CPU with
ps -M -p PID: a thread pinned near 100% while the main thread waits is
state a fresh isolated Bmacs lacks, so its reproduction will not pause.
A thread looping in _sigtramp under deliver_fatal_thread_signal never
recovers; only restarting Emacs frees it. If the isolated run stays
smooth, run the gap-logging timer in Bob's Emacs for a minute after each
change, such as stopping the profiler, to see whether the pauses persist.

For Lisp-side pauses, size the reproduction from Bob's live Mentat buffers
first: read buffer-size, the length of
mentat--tool-groups and whether a window shows each buffer, read-only.
Seed the largest displayed transcript and the number of streaming
buffers. A fixture several times smaller can show a large speedup that
Bob does not feel. Then reproduce at that size and event cadence, and time
event handling and redisplay separately before attributing the pauses or
changing the renderer.
For before-and-after numbers, add a detached worktree at the base revision
and run it and the patched tree back to back, each in a fresh MENTAT-INSTANCE
with the same seed and workload. Timings drift between separate runs.
Before skipping a redisplay hook's work behind a change key, time the key
and the work it skips with benchmark-run in Bob's displayed windows; a key
costing most of the skipped work adds risk for no gain. A key built on
buffer-modified-tick misses overlay-only changes, such as folding text
with an invisible overlay, so it can skip work that is due.

When checking a pause fix, also verify that saved profiles postdate its
activation. For a native-compiled function, compare the modification time
of (native-comp-unit-file (subr-native-comp-unit (symbol-function F)))
with the merge as a provenance clue. Ask
before reading a running profiler: PROFILER-CPU-LOG starts a fresh log, so
Bob's next profiler-report would lose the earlier samples. Once Bob stops
it, the variables profiler-cpu-log and profiler-memory-log hold the
whole run; summarize them in place without asking. Its samples count
process CPU time, so threads spinning outside Lisp inflate the total;
compare shares, not absolute counts.

Reproduce in a separate Bmacs

  (multiple-value-bind (evaluate stop) (bmacs-glitch:isolated-bmacs)
    (unwind-protect
         (progn
           (funcall evaluate
                    \"(make-frame '((window-system . ns) (name . \\\"Glitch check\\\")))\")
           (bmacs-glitch:capture-frame \"Glitch check\" \"/tmp/glitch-check.png\"))
      (funcall stop)))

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

For freeze-recovery tests, get (emacs-pid) and (expand-file-name
server-name server-socket-dir) from the returned evaluator before
triggering the freeze. Direct the watcher and any follow-up probes to
that exact socket; selecting by process name, CPU use, or the last
attached session can target Bob's Emacs instead. Verify recovery by a
successful round trip on that socket, not by the presence of a backtrace:
a handler can write a trace while the editor remains unresponsive. Use
a fresh daemon for each freeze case so an unrecovered case cannot block
the next one.

Run Mentat ERT tests in a graphical frame

  (multiple-value-bind (evaluate stop)
      (bmacs-glitch:mentat-instance (mentat-kernel:session-directory))
    (unwind-protect
         (bmacs-glitch:run-ert evaluate test-files test-names :timeout 15)
      (funcall stop)))

Pass worktree-relative test paths such as test/mentat-gpu-cards-test.el
and a list of exact ERT name strings. Tests share one non-focusing NS frame
and one daemon. The result lists pass, skip, failure, or timeout for each
test run. A timeout kills the daemon, even if Emacs cannot service timers.
Start a new instance to run any remaining tests. A graphical frame does not
satisfy other skip conditions, such as a missing GPU capability. Pass the
session directory (or the explicit worktree), not UIOP:GETCWD, which is
the kernel process directory. Display the replay buffer in the isolated
frame before feeding events. For transient activity rows, follow the
replay procedure in references/snapshot-format.md.

When ERT needs a deterministic timer, intercept only its target callback
in run-at-time and delegate all other callbacks to the original function.
Graphical code can schedule and cancel real animation timers during the
same test; a blanket stub can pass in batch and fail in a frame.

The installed Bmacs and local Elpaca builds provide dependencies. The daemon
uses -Q and a private socket. This is process isolation, not a filesystem or
network sandbox. Run trusted worktrees and tests only. No live Emacs reload
is needed.

Validate a new Mentat command, menu or view

Edit worktree Elisp with :LOAD NIL and start a fresh MENTAT-INSTANCE
with TITLE. Send all probes to its returned evaluator, not EMACS-EVAL.
Capture the frame by that title when appearance matters beyond state.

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
- For changed tabulated-list columns, keep a populated buffer open across
  that same reload and refresh it through the real command. Compare its
  buffer-local tabulated-list-format with the entry vector lengths: the
  new row producer can run while the existing buffer keeps its old schema.
  Opening a fresh buffer only verifies initialization.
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

For a view that correlates a Pi result with a pending command, use an
ERT fixture that invokes the command with an intercepted send. Build the
reply from the emitted request ID and feed its JSONL through the normal
RPC event handler with the originating session. Check that a reply from
another session leaves the request pending before sending the matching
reply. Inspect the resulting view and activate its action with the next
outbound call stubbed. Run that test in isolated Bmacs; replaying a result
alone cannot establish the pending request or verify its routing.

Capture and replay a synthetic RPC fixture

  (multiple-value-bind (evaluate stop)
      (bmacs-glitch:mentat-instance worktree)
    (unwind-protect
         (bmacs-glitch:capture-rpc-fixture evaluate events capture-directory)
      (funcall stop)))

EVENTS is a nonempty list of Pi RPC event objects encoded as single-line
JSON strings, in wire order. Supply trusted events, not RPC responses or
lines from a diagnostic capture. No Pi process starts. The helper shows
its rendered buffer in the isolated frame and returns the pathname of a
new standard diagnostic JSONL file. Raw events and normalized render
records are written by Mentat's recorder; relative timings describe the
feed, not the original source. Capture the frame before calling STOP.
The capture survives STOP. To replay it in the same instance, evaluate
(with-selected-frame bmacs-glitch--frame (funcall-interactively
#'mentat-diagnostic-replay-capture FILE)): only an interactive call shows
the replay buffer; a plain call returns the view and displays nothing.

Compare visual prototypes

For transcript clutter, first replay one peer reply and a run of adjacent
job and peer events. Check what already folds and which links work before
proposing new interactions. Bob prefers muted inline rows for routine
communication, without card backgrounds, borders or extra vertical padding.
Try removing that styling before grouping events: even folded cards can
dominate the conversation. Keep failures needing attention distinct and
verify disclosure, timestamps and session links still work. Replay a
collapsed row between prose and a tool, too: inspect the visible lines on
both sides, since neighboring entries can add gaps even without a card.
Gaps came from three places, so check each: a hidden usage row can leave
the blank line before it visible (test INVISIBLE-P per line, not raw
text); mentat--gpu-card-top-spacer adds an overlay gap above the next
card that buffer text never shows; and a one-line session or peer preview
can end with the blank line that separates tool outputs.

For a requested live demo, run a harmless owned job with a unique label
using START-JOB and let it finish independently. WAIT-JOB or JOB-RESULT
can consume the result before the notification arrives. After delivery,
use save-excursion to find the label in the conversation and check
(get-text-property (point) 'mentat-gpu-card-style) for inline and
(invisible-p (point)) for nil. Do not echo the row in Markdown: a second
lookalike makes the real disclosure harder to identify.

Use the same rendered RPC fixture, theme, font, and frame size for every
variant. Take a baseline, then substitute the drawing code with the
isolated evaluator only; no live reload or product edit is needed. For
views used while an agent works, capture each variant both at the same
in-progress prefix of the fixture and at completion. A finished view can
show details that the running status displaced. If a
variant changes native decorations, clear the old handles and redisplay
before capturing. For animation, capture several phases with the same
crop so a single screenshot does not hide the effect. Check both PNGs with
sips -g pixelWidth -g pixelHeight: the same logical frame can produce
images at different backing scales. Normalize them for visual comparison;
use the native rect in logical pixels to measure size and alignment. For a
mark sized relative to its slot, compare both diameter and center offset,
and try a non-default value through Customize on the same fixture.

When responsiveness matters, compare a typical fixture and a realistically
large batch with the same rows visible in each variant. Measure the actual
command inside the evaluator: take `float-time' before it and after
`(redisplay t)', since rendering can happen after the command returns. Time
opening a capture separately from operating on the replayed view, and check
the collapsed state for work done before disclosure. If the large case
stalls, report the timings and a practical fallback before changing display
policy.

Replay saved session history

  (bmacs-glitch:replay-history evaluate session-file :start 21097 :end 21101)

Renders lines of a Pi session JSONL file as a get_entries response, the
path Mentat takes when reopening a session. Use it for glitches in durable
history; use CAPTURE-RPC-FIXTURE for live streaming. A slice renders on
its own: its first entry becomes the root. If Bob points to an existing
transcript entry, use SESSIONS:SEARCH-TRANSCRIPT (DOC 'SESSIONS) with the
session ID and a distinctive phrase to get session_file and the match's
line. Replay just that line when it stands alone: using the actual
record catches old payload shapes a synthetic fixture may miss, without
opening the rest of the conversation in the isolated editor.
For a compact row with details on demand, probe both states: assert the
status is present and raw diagnostics are absent, then activate the
rendered button and compare the revealed text, including any log path,
with the original record. Capture the frame before STOP when appearance
matters beyond state.

For missing Learning patches, see Learning receipt patches in
references/known-issues.md.

To check a rendering change on every path, feed the same saved records
live, replay that capture, then REPLAY-HISTORY the records, and compare
the visible text of each buffer. For live events, wrap each record's
message in message_start and message_end between agent_start and
agent_end. A custom_message record becomes a message with role
\"custom\" and its customType, content, display, details and timestamp.
Saved lines are entries, not events, so they cannot be fed as-is.
Preserve relevant durable run markers in their original order by wrapping
custom entries as entry_appended events; don't turn metadata into messages.
For a missing reply near a disclosure, see the folded-card procedure in
references/known-issues.md before narrowing the fixture to the final text.

Known issues

Before investigating from scratch, compare the report with
references/known-issues.md in this skill's directory."))
