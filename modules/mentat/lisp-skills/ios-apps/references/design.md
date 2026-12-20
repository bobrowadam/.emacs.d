# Read before designing or redesigning app UI

Mentat apps should look and move like Mentat in Emacs, not a generic
chat app.

1. Prototype: for a design request, build one uncommitted clickable
   HTML file under ios/prototype/ (390×844 frame, realistic data).
   Check screens and animation states with agent-browser, then
   `errors`; give Bob the path.
2. Look: read face colors with emacs-eval. Flat transcript, no bubbles;
   reuse Mentat glyphs (› band, ▸ thinking, tool markers, footer). One
   Theme.swift palette, forced color scheme.
3. Motion: port exact paths and timings from mentat-gpu-marks.el and
   mentat-animation.el; tool markers in mentat-tool-view.el. Drive
   loops (spinners, gears) from TimelineView(.animation) and the date:
   an onAppear withAnimation(.repeatForever) also animates layout, so
   in a toolbar the icon slides while it turns.
4. Interaction: the composer takes prompts only. Put commands (; quick
   actions, saved prompts, abort) in a top-bar menu whose bridge route
   runs the Emacs command in the conversation buffer. Hide the composer
   behind a floating button until writing. A transcript tap must close
   the keyboard: add .simultaneousGesture(TapGesture()) clearing focus,
   since SwiftUI only drag-dismisses and simultaneous keeps row taps.
   Send optimistically: dim the prompt row until recorded or queued;
   restore text on rejection.
5. Parity with an Emacs view: list its features from the Emacs
   renderer first. Have the bridge compute derived data (work status,
   parent labels, filter groups) with the same Emacs functions; the app
   only renders. Live lists refresh on a timer, on foreground and on
   return from detail, not only on pull, or status goes stale.
6. After approval, build in SwiftUI with (doc 'ios-apps "simulator-ui").
