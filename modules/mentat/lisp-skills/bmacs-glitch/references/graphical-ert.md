# Run Mentat ERT tests in a graphical frame

With the evaluator from references/isolated-bmacs.md:

```lisp
(bmacs-glitch:run-ert evaluate test-files test-names :timeout 15)
```

Pass worktree-relative test paths such as test/mentat-gpu-cards-test.el
and a list of exact ERT name strings. Tests share one non-focusing NS frame
and one daemon. The result lists pass, skip, failure, or timeout for each
test run. A timeout kills the daemon, even if Emacs cannot service timers.
Start a new instance to run any remaining tests. A graphical frame does not
satisfy other skip conditions, such as a missing GPU capability.
Display the replay buffer in the isolated
frame before feeding events. For transient activity rows, follow the
replay procedure in references/snapshot-format.md.

For focus tests, assign each split's buffer explicitly with `set-window-buffer`.
A split inherits the original buffer, which may already show a session from
an earlier probe. To test fallback after the entry window disappears, select
two eligible windows in order, then an ineligible window, then the entry
window. Open the view, delete the entry window and quit. Assert the exact
window selected, not just its buffer. Run once from a conversation as well
as from scratch.

When ERT needs a deterministic timer, intercept only its target callback
in run-at-time and delegate all other callbacks to the original function.
Graphical code can schedule and cancel real animation timers during the
same test; a blanket stub can pass in batch and fail in a frame.
