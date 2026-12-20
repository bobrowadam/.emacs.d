# Verify retention and deletion across storage copies

1. Map docs and product promises to raw objects, queues, dead letters,
   processing rows and drafts. Separate content from metadata. Mark the
   handoff to shared storage; keep platform policy out of feature fixes.
2. Check each copy's foreign keys and delete paths for completion, expiry,
   unlink, chat and account deletion. Retry caches can outlive the chat.
3. Before proposing earlier deletion, trace retries before and after durable
   delivery and on terminal failure. Check what prevents repeated actions:
   a saved answer's presence may suppress a second operation even when no
   one reads its text. Distinguish clearing the body from removing the record.
4. Trace pruning to startup through flags and credential checks. Compare
   writers to cleanup owners: one disabled poller can stop other channels'
   expiry. Test cleanup with messaging off and with one store failing.
5. Separate configured periods from enforcement. When authorized, verify
   live lifecycle rules, worker settings and aggregate overdue counts using
   the expiry timestamp and sweep interval. A scheduling defect alone
   doesn't prove customer data exceeded its retention period.
