# Classify screenshot, decoration and raw markup defects

C or Capture submenu copies handoff. Read README.txt, state.eld, frame-N-screen.png and
frame-N-metal.png. Both images: check faces, display, layout and Metal. Screen only: match
tracked rect properties, owner and shape, otherwise untracked layers, child frames and macOS
overlays. gpu-decoration-* normally overlays Metal via Core Animation unless
BMACS_CA_DECORATIONS=0. Trace lisp/gpu.el, src/mtlfns.m, src/mtlterm.m and mentat-gpu-* or
mentat-animation.el.

Raw Markdown: compare saved input including whitespace/headings, classify exact entry and
reproduce composer send. Keep Pi payload unchanged. Raw questions JSON: compare saved fence
and object-per-line with questions; replay valid input, trace unsupported formats via
instruction-audit.
