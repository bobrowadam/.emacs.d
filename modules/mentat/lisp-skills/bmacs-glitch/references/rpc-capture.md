# Late snapshots and RPC captures

Ask Bob to turn on session RPC recording from the Capture submenu; it
reloads the session so Pi starts the recorder. Captures are JSONL files in
mentat-diagnostic-capture-directory.

Records have an elapsed offset from capture start; the file name gives the
start time. Map snapshot local time to that offset. Replay without Pi using
mentat-diagnostic-replay-capture (relative timing keeps recorded gaps), or
step through with mentat-diagnostic-inspect-capture. Replay in an isolated
Bmacs and log decoration rects on each redisplay around the offset.

# Capture and replay a synthetic RPC fixture

With the evaluator from references/isolated-bmacs.md:

```lisp
(bmacs-glitch:capture-rpc-fixture evaluate events capture-directory)
```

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

Compare the displayed buffers by name before and after interactive replay.
Selecting the frame alone can leave the evaluator in an unrelated buffer.
For matched screenshots, keep only the selected replay window with
`delete-other-windows` in the isolated frame: interactive replay can split
it, which changes wrapping and cuts off rows. If the live fixture used GPU
cards, run `(mentat-gpu-cards-mode 1)` in the replay buffer and redisplay;
the new buffer need not inherit that opt-in mode. Run this probe in the
isolated evaluator, replacing `buffer-size` with the rendered property or
count under test:

```elisp
(mapcar (lambda (window)
          (with-current-buffer (window-buffer window)
            (list (buffer-name) (buffer-size))))
        (window-list bmacs-glitch--frame 'nomini))
```
