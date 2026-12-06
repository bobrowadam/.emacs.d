(defpackage #:bmacs-glitch
  (:use #:cl)
  (:export #:replay-history #:isolated-bmacs #:capture-frame #:mentat-instance #:run-ert #:capture-rpc-fixture)
  (:documentation "Investigate visual glitches in Bmacs or Mentat. Use this skill when Bob
reports a visual glitch, sends a screenshot, or gives a /tmp/gpu-glitch/
snapshot path.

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

C in a Mentat conversation runs bob/gpu-snapshot directly, without opening
a menu. It saves the capture in a directory named by local time and puts a
paste-ready diagnostic handoff with a link to that directory on the kill
ring. Start with README.txt, frame-N-screen.png, and state.eld.

In mentat-menu, g opens Capture. Its s, v, and a keys take a snapshot,
record video, or capture audio. V still records video directly from the
conversation.

- frame-N-screen.png: The visible pixels captured first, including the title
  bar and anything overlaid on the frame. This is what Bob saw.
- frame-N-metal.png: Metal texture readback (text, faces, and cursor), without
  Core Animation decorations.
- state.eld: Time, last-command, child frames, and per-frame geometry, scale,
  windows (edges, start, end, point, cursor), and decorations. :tracked lists
  Lisp decorations with owner buffer, requested :properties, and sampled
  :native state. :untracked lists native decorations Lisp lost track of.

Each window's :text-decorations places decorations such as Mentat's
shimmering activity label on the text they repeat. :row-y is where Emacs
laid the text out, :region-rect what gpu-decoration-region measures at
snapshot time, and :sent-rect the last rect sent. If :sent-rect disagrees
with a matching :row-y and :region-rect, it is stale. If :region-rect
disagrees with :row-y, it is mismeasured; :context gives the layout
properties to replay.

For outlines and rails with no text to match, use :drawn-rows (row tops
Emacs last drew) and :rows (visible rows as (START MEASURED-Y), measured by
gpu-decoration-region). A MEASURED-Y not in :drawn-rows is mismeasured; a
:rect that disagrees with correct MEASURED-Y values is stale. :drawn-rows
is nil when Emacs was busy; then compare with the screen image.

Coordinates are logical pixels from the top-left of the frame's content.
Multiply by :scale for image pixels. Metal starts at the content origin;
the screen image starts at the outer frame, offset by the title bar height
(the difference in image heights).

Late snapshots and RPC captures

A snapshot taken after the glitch ends shows only correct state. A bad
response card outline once lasted about 0.5 s. Ask whether the glitch was
still visible when Bob pressed C. If not, use the snapshot's time to find
the moment in the session's RPC capture.

In the Capture submenu, r toggles session RPC recording
(mentat-diagnostic-toggle-session-capture). Toggling reloads the session so
Pi starts or stops the recorder; a plain reload keeps the choice. The
footer shows filled-dot diagnostics during recording and hollow-dot N
diagnostics for saved captures. In the same submenu, o opens the current
capture, x deletes the session's finished captures, and X deletes all
finished captures. Captures are JSONL
in mentat-diagnostic-capture-directory (~/.emacs.d/mentat/diagnostics/);
a session warns at mentat-diagnostic-capture-warning-size (3 GB).

Records have an elapsed offset from capture start; the file name gives the
start time. Map snapshot local time to that offset. Replay without Pi using
mentat-diagnostic-replay-capture (relative timing keeps recorded gaps), or
step through with mentat-diagnostic-inspect-capture. Replay in an isolated
Bmacs and log decoration rects on each redisplay around the offset.

Locate the glitch

- In screen and Metal: Look at faces, display properties, window layout,
  and the Metal renderer.
- Screen only, matching a :tracked rect: Compare :properties with the image
  and find the constructor by owner and shape (e.g., rounded-rectangle
  outlines are Mentat cards).
- Screen only, no matching rect: Check :untracked, visible child frames
  such as Corfu, and other macOS windows or overlays.

gpu--decoration-state reports rect, opacity, and whether geometry and
opacity tracks are active. It does not report keyframe progress such as
:stroke-end tracing. One snapshot cannot distinguish an animation caught
mid-flight from a stuck one. Ask for two snapshots about a second apart;
an unchanged partial decoration is stuck. Running Mentat cards trace for
0.5 s; scrolling a card back into view recreates it.

Check live state

First check whether the owner buffer is displayed. Mentat removes a buffer's
decorations when no window shows it. Read-only probes of gpu--decorations,
window geometry, and buffer properties are fine. Ask before capturing or
visually inspecting Bob's active Emacs. Never switch or scroll his buffers,
select windows, or bring Emacs forward.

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
Never install, replace, or restart Bob's Bmacs without approval.

Run Mentat ERT tests in a graphical frame

  (multiple-value-bind (evaluate stop)
      (bmacs-glitch:mentat-instance worktree)
    (unwind-protect
         (bmacs-glitch:run-ert evaluate test-files test-names :timeout 15)
      (funcall stop)))

Pass worktree-relative test paths such as test/mentat-gpu-cards-test.el
and a list of exact ERT name strings. Tests share one non-focusing NS frame
and one daemon. The result lists pass, skip, failure, or timeout for each
test run. A timeout kills the daemon, even if Emacs cannot service timers.
Start a new instance to run any remaining tests. A graphical frame does not
satisfy other skip conditions, such as a missing GPU capability.

The installed Bmacs and local Elpaca builds provide dependencies. The daemon
uses -Q and a private socket. This is process isolation, not a filesystem or
network sandbox. Run trusted worktrees and tests only. No live Emacs reload
is needed.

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
The capture survives STOP. Open it with mentat-diagnostic-replay-capture.

Replay saved session history

  (bmacs-glitch:replay-history evaluate session-file :start 21097 :end 21101)

Renders lines of a Pi session JSONL file as a get_entries response, the
path Mentat takes when reopening a session. Use it for glitches in durable
history; use CAPTURE-RPC-FIXTURE for live streaming. A slice renders on
its own: its first entry becomes the root. Capture the frame before STOP.

Known issues

- An intermittent thin cream outline near the frame bottom, not in Metal
  readbacks, has no identified source.
- A partly drawn Mentat response card outline matches an interrupted
  :stroke-end trace; not confirmed stuck.
- A response card outline can briefly extend past the card during streaming
  with tool calls. An isolated reproduction on 2026-11-08 did not support
  changing Bmacs anchor commits, so the change was not made. Wait for a
  snapshot or RPC capture from a recording session (e.g., Gist Orchestrator
  in bradwell-monorepo).
- Filled decorations can cover the animated cursor despite the documented
  cursor-above-decorations contract: Metal draws it below Core Animation.
- Mentat response-bottom line-spacing can stretch region highlights and
  the newline cursor into the space below the last text row. The snapshot
  /tmp/gpu-glitch/20261027-152855/ shows it in both images, with a 72-pixel
  cursor and 24-pixel text rows. Emacs includes the extra spacing in newline
  glyph height, even upstream. This is an unresolved Mentat layout artifact,
  not evidence of a GPU-only defect. No layout fix has been validated.
- For a card bottom edge crossing into the next prompt, two causes are fixed:
  Mentat measured through hidden usage rows (Mentat 3d06304), and
  gpu-decoration-region put a region end above window-start at the window
  top (Bmacs 6ae4a85389d). On older Bmacs, an edge at the window top when the
  card ended above it is the latter cause. Compare requested and drawn :rect.
- gpu-decoration-animate with :rect and 'spring fails with
  \"Property cannot animate with keyframes\"."))
