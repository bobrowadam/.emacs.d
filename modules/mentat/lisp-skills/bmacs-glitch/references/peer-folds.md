# Check blank transcripts and stray fences in peer cards

Inspect details.text and mentat--references-strip info string, not envelope. Filter display
only. Check overlay bounds, invisible and mentat-peer-fold. Replay handoff then reply in live
and history; only reply has inReplyTo, replyRequired isn't a fold. End without question/card.
Before redisplay or prompt call mentat--buffer-rerender-for-width then
mentat--buffer-sync-open-response-card. Reverse order can mask full-buffer overlay.

Check presence and invisible-p separately for both headers, bodies, work and next prompt.
Handoffs, new requests and waiting replies (blocked, followup) start expanded; done replies
start folded. Re-find `← Sender` after each redraw and call `(button-activate (button-at
(match-beginning 0)))` on the arrow. The sender name opens the session instead.

Fold a waiting row before the next prompt. Update its status and verify the header changes
while the body and its response stay hidden. Expand again and check both return without
hiding neighbors. Check expanded prose for stray metadata or fences. Capture both states.
