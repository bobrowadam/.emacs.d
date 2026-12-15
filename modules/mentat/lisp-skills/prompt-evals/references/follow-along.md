## Mentat reply length

1. Sample JSONL under both `~/.pi/{agent,agent-private}/sessions/`.
   Filter assistant messages by timestamp and `message.model`, not file
   mtime or the current session model. Deduplicate copied history by
   timestamp and content. State the window, sampling limits and counts.
2. Count `text` blocks in `stopReason: stop` replies separately from
   progress prose in `toolUse` messages. Drop `mentat-refs` and
   `mentat-outcome` fences from visible words, retain link labels and
   report hidden output separately. Measure question cards as rendered
   or report them separately; their JSON is not what Bob reads.
3. Compare median and p90 by task type and role. Inspect adjacent turns
   before labeling repeated phrases or bullets as padding. Separate
   automatic notifications from Bob's follow-ups. Check `message.provider`
   and `message.thinkingLevel`; different task mixes confound effort
   comparisons.
4. Match the run's `prompt-observability-prompt` record to the reply.
   `data.effectiveSystemPrompt` shows Pi's instructions. Check the installed
   bridge's preset, effort mapping and thinking display before claiming
   what reached the model. A Pi transcript alone is not a frozen provider
   request. Label manual rewrites as examples, not measured improvements.
5. Before proposing where guidance goes, list only prompt sources that
   load in Bob's sessions. Shipped extensions such as Behaviors load only
   when the profile's `:agent-features` in `bob-mentat.el` lists them, so
   reading the source tree overstates the prompt; check the effective
   prompt and the profile's git history. Bob expects length guidance
   tailored per provider and model (Anthropic versus OpenAI), not one
   global rule.

## Research web app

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
once the prefix is cached. Pull the session's research-service log
lines by session ID: `webapp_agent_model_stream_timing` gives each
model call's duration and `first_content_ms`, `tool_call_executed`
shows which tools each mode called, and the per-turn summary event
gives `response_mode`, first-text and end times and output tokens.
Divide output tokens by call time for the model's token rate, and
compare first-text with end: text arriving within a fraction of a
second of the end was buffered, so a slower mode feels no slower.
A local first-byte stall of 20–30 s says little about production:
the dev Bedrock account stalls far more often, so check the same
model's stall share in production logs before chasing it, and
rerun stalled local cases rather than average them in.
For where production turns spend their time, query the trace spans
in `traces-*` for research-service, not the log events:
`webapp_agent_send_message` is the turn, `webapp_agent_model_call`
each model call, and `tool:NAME` each tool execution, with
`duration` in nanoseconds; group by name for call counts and total
minutes, and by `trace_id` for per-turn counts. Tool spans' parent
is the turn, not the round. Do not count tools per round from
`webapp_agent_tools`' `tool_names` with MV_COUNT or MV_FIRST: ES
stores keyword multi-values sorted and deduplicated, so ten calls
to one tool read as one and the "first" tool is alphabetical.
Before starting a latency investigation, check this session's
ledger and its sub-sessions' reports: an earlier child may already
have traced the cause.
The dev-only rerun menu overwrites the stored answer, so compare
modes' timings from the logs and ask Bob for the answers' text.
For a quick script inside the pod, run the service's
`.venv/bin/python`; the image's system python lacks dependencies. To check that per-turn text sits after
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
When an answer breaks a rule Bob expects, such as a closing offer
despite a no-follow-up reminder, `git grep` the rule in `HEAD` and in
`origin/main` before blaming the model: a feature branch behind main
runs the old base prompt and per-turn reminders, so mode prompts are
being tested on a base that will not ship. Offer to rebase first.
Keep a numbered list of the exact messages Bob sends and each
turn's word count under each variant. Once the variant or
reminder changed mid-chat, the turns no longer compare, so
when he settles on settings, give him the list to resend in a
fresh chat and compare each turn with its earlier versions.
Watch drafting turns for a draft written in the chat and again
into a document: it doubles the longest output and its time.
