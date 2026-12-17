# Bound live profiling and distinguish waits from CPU work

Watchdog: match incident directory via emacs-watchdog. Compare main-thread samples to later
SIGUSR2 stack. :lisp is fallback, not loop proof. Separate recovery and cause. Read
profiles.md for saved runs, streaming.md for reproductions.

Never replace running profiler or read it without asking (PROFILER-CPU-LOG resets samples).
Check profiler-running-p first. For authorized CPU profile add 50ms timer recording gaps
>200ms. Arm one-shot stop for both at ~95s in same evaluation. Kernel job stops both at ~90s
via idempotent unwind-protect and cancels backup.

Uniform gaps suggest timeout. sample PID 10 -file FILE using emacs-pid. Match waits to
source, check other threads via ps -M -p PID. Spinning _sigtramp under
deliver_fatal_thread_signal requires approved restart; isolated instance may lack this state.
Recheck gaps after each change.
