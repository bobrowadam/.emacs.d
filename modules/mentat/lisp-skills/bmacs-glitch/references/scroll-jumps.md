# Reproduce scroll jumps and stalls

- Video: ffprobe for rate and size; contact sheet with ffmpeg fps=4,tile=3x6 to find the
interval. Use every frame there. Match fixed patches at vertical offsets (mean absolute
difference) for two text regions and a stationary one. Report direction, range and
displacement; separate Retina from logical pixels. Only wheel events in recent-keys show
input.
- Identify input, direction and follow state. Read point vs point-max, window start and pixel
vscroll without moving the view. Match folds and geometry; history replay starts at the last
compaction, so set its depth via mentat--buffer-compaction-aware-entry-path when the live
view has more.
- From the bottom: align with follow before each trial, then suspend follow and
(vertical-motion -1 WINDOW); verify point left the end.
- Run the real binding in the isolated command loop and compare with the underlying command.
Wheel events: (vector (list 'wheel-up (posn-at-x-y 100 160 WINDOW) 0 nil '(0.0 . 1.0))).
Replay sustained bursts and check progress after each step.
- count-lines fed to move-to-window-line mismatches display rows and can snap to the end.
Wheel and page keys need separate probes.
