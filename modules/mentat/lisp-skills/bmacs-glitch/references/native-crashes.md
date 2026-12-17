# Distinguish renderer faults from worker shutdown

Compare triggered stacks across Emacs .ips reports (skip first line). Match executable UUID.
Fault below _sigtramp differs from shutdown abort and saved return addresses after calls.
Inspect symbol offsets with lldb. Check temporary object and matrix lifetimes across
unblock_input reentry and autorelease pool drains. Use disposable instrumented build on
verified private socket, scoped NSZombieEnabled, mapped fixture and stderr, not exit alone.
Compare identical reentry via normal pending signals before/after protecting complete
operation including early exits. Remove instrumentation and rebuild.

Check every frame_up_to_date caller: echo-only message can precede full redisplay. Compare
committed rect before edit, after message and after redisplay. Nil isn't proof of visible
flicker. For subsecond SBCL-owned workers correlate STOP and unified logs before blaming
heap. Keep worktree builds out of shared checks; git diff --check BASE HEAD.
