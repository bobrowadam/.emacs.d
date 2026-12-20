# Verify retention and deletion claims

Separate code and config evidence from deployed behavior.

1. If the checkout lags the branch under review, read it with
   `git show origin/main:path`.
2. List where a channel keeps data: tables (with later ALTERs), queues
   and DLQs, buckets, drafts, reminders, feedback, link codes. Stop at
   shared platform storage.
3. For each, find what deletes it: prune query, column cleared on finish,
   lifecycle rule, queue retention, FK cascade.
4. Check that the deletion runs:
   - A prune loop in a feature-flagged poller stops when the flag is off.
   - A shared table pruned by one channel's loop isn't pruned where that
     channel is off.
   - Cleanup failures logged only as warnings fail silently.
5. Unlinking usually removes only the link row. A `user_id` without an FK
   outlives the user, and an FK without `ON DELETE` blocks deleting one.
6. Undocumented DLQ retention, or text kept where other channels clear
   it, is a docs mismatch.
7. Report missing tests and what stays unverified: runtime flags, applied
   Terraform, old rows, third-party retention.
