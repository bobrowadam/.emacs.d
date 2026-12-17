# Find replies hidden in folded cards or missing receipts

1. Replay from the initiating prompt through the final answer, including tool turns and
notices. Expand with RET; if text appears, trace which card claimed it before renderer
clipping.
2. Separate what started the run from what arrived during it, using Pi run markers and
ordering. The last notice before an answer doesn't own it. Fix ownership only from durable
evidence; leave uncertain replies visible.
3. Check live-shaped, recorded replay and saved history both ways: prompt answers stay
visible, job replies still fold. Probe a phrase after the preview line.

Learning receipt patches: check the hash with git cat-file -t in the worker's skill
repository and compare with live mentat-learning-skill-roots; receipts carry no path. Await
the async lookup; the patch must appear inline without opening a diff buffer.
