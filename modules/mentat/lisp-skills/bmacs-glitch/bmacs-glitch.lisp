(defpackage #:bmacs-glitch
  (:use #:cl)
  (:export #:replay-history #:isolated-bmacs #:capture-frame #:mentat-instance #:run-ert #:capture-rpc-fixture)
  (:documentation "Validate Bmacs and Mentat UI changes and investigate rendering glitches,
scroll jumps and crashes. For a visual check of a new Mentat view, use
MENTAT-INSTANCE and CAPTURE-FRAME as in references/isolated-bmacs.md.
Also use this skill when Bob sends a screenshot or video or gives a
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

Bob captures with C in a Mentat conversation or mentat-menu's Capture
submenu; the kill ring gets a handoff linking the directory. Start with
README.txt, frame-N-screen.png (what Bob saw), frame-N-metal.png (no
decorations) and state.eld. For fields, coordinates and stale versus
mismeasured rects read references/snapshot-format.md in this skill.

Ask whether the glitch was still visible at capture. A late snapshot may
miss a half-second glitch; use its time to locate the moment in the RPC
capture (references/rpc-capture.md).

Locate the glitch

- Raw structured Markdown: compare live text with the exact saved user
  message, including leading whitespace and optional headings. Check the
  classifier on that entry, then reproduce the composer send if its origin
  is unclear. Verify display fixes leave the payload sent to Pi unchanged.
- Raw JSON instead of a questions card: check the exact saved reply's fence
  and object-per-line shape against (doc 'questions). Replay valid input;
  for unsupported input trace the turn's guidance with (doc 'instruction-audit).
- For icon colors or missing live markers see references/known-issues.md.
- In screen and Metal: check faces, display properties, layout and Metal.
- Screen only with a :tracked rect: compare :properties with the image and
  find the constructor by owner and shape (rounded outlines are Mentat cards).
- Screen only with no match: check :untracked, child frames such as Corfu,
  and other macOS windows or overlays.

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

Distinguish fix branch, integration branch and live code. Replay the same
case in fresh MENTAT-INSTANCEs on both branches. If ambiguous, compare a
read-only live probe with both: SYMBOL-FILE may name a rebuilt file.
A fix with Bmacs and Mentat halves lands only when both are merged and the
installed app is rebuilt: check git log bob..BRANCH in Bmacs before calling
it done, because Mentat's half can merge while the Bmacs branch waits.
When you remove an effect such as a border animation to isolate a placement
fix, log restoring it in Mentat's todo.org, since the follow-up is
otherwise lost once the fix merges.

Pauses and freezes

For pauses, freezes or saved profiles read references/pauses.md before
profiling Bob's Emacs.

Isolation

Use only trusted worktrees, tests and inputs. A private -Q daemon isolates
processes, not files or the network. Use MENTAT-INSTANCE's returned evaluator,
not EMACS-EVAL, and keep frames non-focusing (no-accept-focus, no-focus-on-map,
z-group below). For a replay that must not touch Bob's state, set private
HOME, user-emacs-directory, registry, XDG and PI_CODING_AGENT_DIR paths
inside the daemon before loading Mentat. Set mentat-pi-program to
/usr/bin/false for rendering-only replays and verify the resolved home and
registry before feeding events. The default MENTAT-INSTANCE only redirects
the registry; use ISOLATED-BMACS and set up Mentat in its evaluator when
full file isolation is required.
Always STOP the daemon. Never install, replace or restart Bob's Bmacs
without approval. Once approved, stage the merged fix from the kernel as a
job: python3 admin/bmacs/manage.py prepare /Users/bob/source/emacs-build
--signing-identity 'Bmacs Local Development' in /Users/bob/source/emacs.
Give Bob the printed install command to run from Terminal: the installer
refuses an ancestor Emacs and quits and reopens Bmacs at once, interrupting
busy sessions, so never promise it waits for his next restart.

Known issues and procedure selection

Before investigating from scratch compare with references/known-issues.md.

Read the applicable procedures before each operation:
- Start or recover a daemon, set startup switches or capture an isolated
  frame: references/isolated-bmacs.md. Verify recovery on the exact socket.
- Diagnose or review a fix for a native redisplay crash: see Native
  renderer crashes in references/isolated-bmacs.md for symbolication,
  forced reentry and hook-caller checks.
- Run graphical tests: references/graphical-ert.md.
- Investigate a footer, picker, Embark action, key, button, menu or read-only
  view, or verify restart, reload or request routing: references/command-and-view-validation.md.
  Test the named picker through its actual binding. A related composer
  command or a successful target lookup does not verify that interaction.
- Reconstruct timing, stream events or replay a diagnostic recording:
  references/rpc-capture.md. A synthetic feed cannot establish original timing.
- Reopen durable history or compare live, replay and history paths:
  references/history-replay.md. Use the actual saved entry for reported
  transcript defects, not a synthetic substitute.
- Compare prototypes, theme colors, typography, spacing, animation, peer rows or
  responsiveness: references/visual-comparison.md. Measure drawn decoration
  state after redisplay, not just submitted properties. Keep handoffs and
  new peer requests fully visible with their work. Only incoming replies
  start folded. Check both states as in references/history-replay.md.
  Match routine thinking headers to reminder notices. Keep expanded text readable
  and cancellation visually distinct. Bob prefers user messages to stand
  out more than the footer. Keep the footer close to the conversation
  background and its secondary text legible. For Mentat in Pi Dark and
  dark Kanagawa, Bob prefers near-white prose and prompts, bright silver
  details, and modest weight differences. Keep these changes local to
  Mentat. Preview color changes before persisting them; contrast ratios
  guide the choice, not the final verdict."))
