When Bob tests by hand and asks you to follow along, find his
newest chat in the local sessions table and read its text parts
after each turn; wait for the assistant row, since it appears
only when the reply finishes. Review each answer for substance
and for length against the question's shape, then suggest the
next message and what a good answer to it looks like. For a
latency question, read the service's per-turn usage log: time to
first token, time to first visible text, and output tokens
against the visible words; the gap is hidden reasoning, usually
the largest share, while the system prompt's size barely matters
once the prefix is cached. To check that per-turn text sits after
the cache breakpoint, run a two-turn chat that opens no document
and read the research service's `webapp_agent_model_stream_timing`
log events for that session ID: turn 2's first call should read
more cached tokens than turn 1's, covering the previous user
message. A turn that opens a document changes the tool set and
rebuilds the whole cache, so it cannot show placement. When a turn reports a tool error, trace
it before judging the prompt: follow the agent service's HTTP
error log to the called service's log by request ID, since a local
setup fault, such as expired cloud credentials, surfaces as a
generic 500.
Keep a numbered list of the exact messages Bob sends and each
turn's word count under each variant. Once the variant or
reminder changed mid-chat, the turns no longer compare, so
when he settles on settings, give him the list to resend in a
fresh chat and compare each turn with its earlier versions.
Watch drafting turns for a draft written in the chat and again
into a document: it doubles the longest output and its time.
