# Summarize saved profiles without printing closures

Verify sample postdates activation; native-comp-unit-file mtime is a clue. Read .prof via
profiler-read-profile in separate Emacs. For reports use profiler-report-profile in buffer
without expanding, or stopped profiler-cpu-log/profiler-memory-log. Save via
profiler-write-profile under /tmp for handoff. Keep tree for retries.

Use profiler-profile-log; count symbol once per weighted stack. Check actual shared callers
below command-execute and redisplay_internal. Build profiler-calltree-build normal and
:reverse t. Return names/counts only, symbol-name or package symbols from bytecode constants
(aref fn 2), otherwise placeholder. Never print closures or cyclic objects. Inclusive costs
overlap; depth truncates. Compare shares not duration; spinning threads inflate process CPU.
