# Read before designing or redesigning app UI

Bob wants Mentat apps to look and move like Mentat in Emacs, not like a
generic iOS chat app.

1. Prototype: asked for a design, build a clickable HTML prototype, not
   a text mockup. One uncommitted file under ios/prototype/: a 390×844
   phone frame, each screen with realistic sample data, tappable rows,
   and a notes panel of interactions.
2. Check it with agent-browser: screenshot each screen (a #hash can pick
   one) and timed animation states, then run `errors`. Give Bob the
   path; don't open his browser.
3. Look: read the Mentat buffer's face runs and mentat-*-face colors
   with emacs-eval. Reuse its flat transcript (no bubbles) and glyphs
   (› prompt band, ▸ thinking, tool status markers, turn footer). Port
   the Emacs theme palette into one Theme.swift and force
   .preferredColorScheme.
4. Motion: port native animations with exact paths, timings and colors
   from mentat-gpu-marks.el (Lisp λ, script icon, preparing dot, queued
   clock) and mentat-animation.el (gears, spinners). Markers per tool
   state: mentat--buffer-tool-header in mentat-tool-view.el.
5. Once Bob approves, build in SwiftUI with
   (doc 'ios-apps "simulator-ui").
