# Read when reviewing streaming, scrolling or animation

Screenshots miss stutter; record and measure instead.

1. Repeatable input: serve the app's bridge routes from a small loopback
   server that replays a saved real snapshot's reply as paced deltas on a
   loop (Mentat: `ios/Replay/replay.py`). Pairing must accept
   `http://127.0.0.1`; the simulator shares the Mac's loopback. Run the
   server with start-job (NAME FUNCTION), then launch the app with
   `SIMCTL_CHILD_*` variables pointing at it.
2. Record: `xcrun simctl io booted recordVideo --codec=h264 --force F.mov &`,
   sleep, then `kill -INT` and wait. Cover a full replay cycle.
3. Look: an ffmpeg contact sheet (`fps=6,crop=…,scale=400:-1,tile=6x2`) of
   the bottom half shows clipping and overlap at a glance.
4. Measure: run `scripts/shift.py VIDEO START SECONDS` (numpy via `uv run
   --with numpy python -I`). It prints the per-frame vertical shift of the
   text area. Healthy streaming shows only one-line upward steps; a +N
   followed by -N within frames is a bounce. A long run of ±40 is a scene
   change (navigation, reset), not scrolling. Compare before and after.

SwiftUI pitfalls:
- `proxy.scrollTo("bottom")` on every streamed update in a `LazyVStack`
  jumps and bounces as heights are re-estimated. Use
  `.defaultScrollAnchor(.bottom, for: .sizeChanges)` (iOS 18) instead.
- A floating button over the transcript hides the newest words; give the
  bottom spacer the button's height.
