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
4. Trace each prune to startup through flags and credentials. Check shared
   drafts and completed scheduled actions by kind: expiry can depend on a
   disabled delivery loop. Test startup with messaging off, not just a
   mocked prune call. Check one store failure doesn't block the rest.
5. Config isn't enforcement. When authorized, verify live lifecycle rules,
   worker settings and aggregate overdue counts using expiry time and sweep
   interval. A scheduling gap alone doesn't prove data overstayed.
