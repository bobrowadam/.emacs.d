# Check delayed markers and optimistic state changes

- Stub the RPC sender and hold its callback. Toggle once and redisplay every affected view
before releasing it; check separate entry-ID lookups too.
- Complete with success, then repeat with failure and check rollback to the saved mark.
- Queue a second intent before settling the first; a synchronous mock hides overwrites. Check
the explicit action sent, not just saved state.
- Trace discovery, acknowledgment, durable update and refresh separately. A handled RPC
doesn't prove a durable change.
- Missing live marker with correct History: compare the saved request ID with the prompt's
:entry-id and :ledger-cursor. For Pi user cursors, find the first native message after the
append cursor in get_entries order and verify role and branch; don't match by text. Test live
append, not just replay.
