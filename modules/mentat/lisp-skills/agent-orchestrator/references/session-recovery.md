# Recover a missing reply or interrupted task

On timeout check sessions:outbox before resending via start-job. Check replyRequired,
message-status and busy state. Delivery isn't execution. Find message ID without role filter,
read forward through final answer and revisions, verify checkout and task after compaction.
If no reply requested read the transcript. For earlier decisions search across sessions for
Bob's words, then use ledger with session_file. Recheck current issue or PR.

If no complete answer, inspect last assistant stopReason and errorMessage, not just
latest-reply. For quota exhaustion check worktree status and commits, preserve reminders and
children, and use an authorized replacement on another provider in the same checkout. Include
transcript path and ask to finish existing edits. Report shared fallback quotas. Don't retry
safety refusals through another provider.

After merged cleanup a failed delivery may be stale. Verify before retrying. When a due
reminder targets an unregistered (killed) session, find the live session owning that work
by name or claims and ask Bob before forwarding it there; include the original time window
and focus in the message, since the new owner lacks the old context. Read archived
transcripts for findings; for continued work pass the old transcript to a fresh child. For
takeover or lost links read references/parentage.md.
