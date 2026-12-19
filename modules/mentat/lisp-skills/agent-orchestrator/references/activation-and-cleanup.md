# Verify activation and finish approved cleanup

Read the full report, not just the last reply. After failure probe live state before
retrying. Verify kernel API, Pi caller and affected Pi restart separately. Renew pending
reload approval for stale Pi. After approved restarts check new process, API changes,
attached sessions and pending reloads. Check live-activation.md for Elisp and services.
Report merged, live and cleaned separately.

Before cleanup inspect merge, local work, notes, descendants and activity. Preserve notes,
task status and transcripts. Check current parent, LIST-CHILDREN, git worktree list and
branch. Call worktree:finish without :wait and follow the returned job; :wait blocks past the eval timeout while a blocker such as an unsent prompt persists. To name a stalled job's blockers, call :wait t :timeout 20 inside a longer eval timeout; never clear Bob's draft, report it. After lost IDs recheck inventories. Retry worktree:finish
:remote :keep only on eligible clean merged checkout or remaining session ID. Never force
closure or move windows. Report blockers.

For approved finished children read (doc 'worktree); CLEAN-CHILDREN with own ID and exact
:session-ids. Report kept items and why. Before proposing cleanup read classify.md.
