# Verify retention and deletion across storage copies

1. Match each promise in docs and product copy to the data it covers.
   Trace writes through raw objects, queues and dead letters, processing
   rows, retries and drafts. Separate content from metadata. Mark the
   handoff to shared storage; don't redesign platform policy in a feature fix.
2. For each copy, distinguish clearing on completion, timed expiry, unlink,
   chat deletion and account deletion. Check foreign keys and actual delete
   paths. A reply cached for retries can outlive the chat. Trace retry and
   deduplication reads before recommending when to clear it.
3. Follow each prune call back to startup. Check flags, missing credentials
   and early returns with each channel disabled. Compare all writers to the
   cleanup owner: one disabled poller can stop expiry for other channels.
   Test that cleanup still runs without enabling message processing.
4. Separate configured periods from deployed enforcement. When authorized,
   verify live lifecycle rules, worker settings and aggregate overdue counts
   using the actual expiry timestamp and sweep interval. A scheduling defect
   alone doesn't establish that customer data exceeded its retention period.
