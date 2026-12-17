# Check blank transcripts and stray fences in peer cards

Inspect details.text and mentat--references-strip info string, not envelope. Filter display
only. Check overlay bounds, invisible and mentat-peer-fold. Replay handoff then reply in live
and history; only reply has inReplyTo, replyRequired isn't a fold. End without question/card.
Before redisplay or prompt call mentat--buffer-rerender-for-width then
mentat--buffer-sync-open-response-card. Reverse order can mask full-buffer overlay.

Check presence and invisible-p separately for both headers, bodies, work and next prompt.
Handoff and new requests fully visible; only incoming replies folded. Re-find and activate
each sender button, verify own work toggles without hiding neighbors. Expand before asserting
preceding prose survives without metadata or fence. Capture both states.
