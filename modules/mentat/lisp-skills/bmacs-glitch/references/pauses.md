# Pauses and CPU profiles

For a watchdog alert, read (doc 'emacs-watchdog) and match the supplied
incident directory in (emacs-watchdog:incidents), not the notification time.
Compare the main-thread branches in emacs-sample-*.txt with backtrace.txt
before starting a new profile. Report recovery separately from cause:
:LISP is the classifier's fallback for an otherwise unclassified main
thread, not proof of a loop. The backtrace shows where SIGUSR2 landed
later, not necessarily what blocked the ping.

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

When a stream stalls in `mentat--gpu-card-response-chrome`, keep the
recorded edit diffs expanded and match the reader's follow state. Bob
wants Lisp-published diffs to stay expanded; folding them would hide the
workload rather than fix the cost. Look for repeated suffix scans across
sparse property runs: keep an independent next-transition cursor per
property and advance only the cursors reached. Bounding each lookup by
the card end alone still lets a sparse property rescan the same suffix.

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
