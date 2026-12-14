# Comparing model latency for agent turns

Use when asked whether one model or effort level is faster than another
for a product's agent turns, such as choosing models for response modes.

## Procedure

1. Read the product adapter's request shape, such as its thinking and
   effort kwargs helper, its streaming kwargs (display mode, top-level
   `cache_control`, `max_tokens`) and its system-prompt caching. Call the
   adapter's own helper from the probe, so the probe tracks the product.
2. Write the probe in a new private temp directory. Use the product's real
   system prompt, imported from the service, and about five prompts: a
   simple question, a pasted-document question, short drafting, multi-step
   reasoning and one tool-using turn with a canned tool result.
3. Run inside the service's pod with its own provider client. Pipe the
   script on stdin to the service's virtualenv interpreter, such as
   `kubectl -n NS exec -i deploy/SVC -- env PYTHONDONTWRITEBYTECODE=1
   /app/.venv/bin/python - ARGS < probe.py`: the image's plain `python`
   lacks the service's dependencies. Read PID 1's command line to find
   the right interpreter.
4. Check `kubectl rollout status` first, and smoke-test one turn before
   the full run. Another session editing the deployed worktree restarts
   the pod and kills the exec, so print one JSON line per turn, append
   them to a local file as they arrive, and let the script take a list of
   finished keys to skip on a rerun.
5. Warm each model's system-prompt cache with one tiny call (with and
   without tools) before measuring: production turns usually hit it, and
   the first cold call would inflate one cell.
6. Interleave configurations within each prompt and repetition, and run
   sequentially, so load drift spreads evenly. Two repetitions per cell is
   enough to see differences above the 1–3 s run-to-run spread.
7. Report medians per configuration, then a per-prompt breakdown and a
   short quality read of the saved answers. When comparing costs, price
   uncached input, cache reads, writes by TTL and billed output separately
   using observed usage. Equal base prices can hide a large difference on
   long cached prompts. Verify the serving platform's regional rates; if
   using the application's rate card, label it an estimate rather than
   applying the direct vendor's geography multiplier to a cloud proxy.

## What to measure

- From model request start: time to first content event (including
  thinking), first nonempty answer `text_delta`, last answer delta and
  stream end. A block start can be empty; neither it nor a provider text
  delta measures when the user sees the answer.
- Output tokens from `usage.output_tokens`. Claude 5 models report
  reasoning tokens in `usage.output_tokens_details.thinking_tokens`; use
  that rather than estimating with the count endpoint, which can return no
  count on a proxy.
- Report output tokens and elapsed time separately. Treat tokens per
  second after first content as delivery throughput, not model decode
  speed: buffering can hide most generation before the first event.
- For tool turns, sum time and tokens over every model call until the
  model stops calling tools, and take first text across calls.

## Locating a burst at the end of a stream

1. Start a fresh monotonic timer on each send or rerun. Timestamp the
   first nonempty answer delta in the browser stream, the first rendered
   answer node with nonempty `textContent` (a proxy for visibility), and
   completion. Exclude previous messages, reasoning and tool activity.
   An activity timer may start seconds after send. Bypass typing animation
   in local evals only: it can make a completed burst look like streaming.
2. For the same turn, compare first-to-last text spans and delta counts
   at SDK iteration, server SSE emission and browser receipt. Use local
   elapsed times, not subtraction across machines' monotonic clocks. If
   the SDK already sees a burst, isolate it before changing UI code.
3. In a standalone probe, timestamp HTTP reads and SDK deltas on the
   **same request**. For async HTTPX, add an async `response` event hook
   that replaces `response.stream` with an `httpx.AsyncByteStream` wrapper.
   Timestamp each chunk with `time.monotonic()` before yielding it unchanged;
   delegate `aclose()` to the original stream. Request `Accept-Encoding:
   identity` and verify the response isn't compressed. For synthetic data,
   parse the timestamped chunks in memory after the run: carry incomplete
   SSE lines across reads and assign each complete `data:` line the time
   of its completing read. Match `text_delta` events by ordinal only after
   checking equal counts. Report first byte, first/median/last text arrival,
   end and maximum SDK lag. A burst already at HTTP read rules out SDK
   parsing as the main delay, not a specific provider or network mechanism.
4. Compare a canned `tool_use` / `tool_result` exchange with the same
   evidence inline in the user message. Hold question, system prompt,
   model, effort and tools fixed. Interleave three pairs per model and
   compare median first text and text span alongside answer lengths.
   This excludes tool execution time. Add a third control: keep the tool
   exchange in history, append a short assistant acknowledgment and a new
   user request to answer the original question. This distinguishes an
   immediate post-tool effect from merely having tools in history. Repeat
   with an unrelated tiny result and a similar target answer length.
   Keep inline evidence synthetic and probe-only: moving untrusted tool
   output into user instructions changes its authority.
5. To separate a model change from a proxy effect, replay the same fixture
   on adjacent model generations through the same endpoint first. Then
   hold the model fixed and vary the route (e.g. Bedrock Runtime, Mantle,
   direct vendor API). Verify the model ID per endpoint: Runtime may use
   a regional inference profile where Mantle expects a foundation ID.
   If direct access is unavailable, use another family on both routes as
   a control. Normal streaming there rules out proxy-wide buffering, not
   a model-specific proxy integration. Two endpoints of the same cloud
   are not an independent direct-vendor test.
6. For OpenAI Responses, pair `function_call` and `function_call_output`
   by `call_id` and time nonempty `response.output_text.delta` events.
   Require `response.completed` (Claude Messages: `message_stop`) and
   nonempty text before counting a successful sample. HTTP 200 can carry
   a terminal SSE error; report failures separately from retried timings.
   Check what a streaming option controls before testing it: Claude's
   `eager_input_streaming` streams tool arguments, not the final answer.

## Does buffering matter for short answers?

1. Replay the same post-tool fixture at a sentence, a short paragraph and
   a full explanation (roughly 20, 60 and 180 words). Repeat each three
   times, interleaving models. Record actual character counts: length
   instructions alone don't make answers comparable.
2. Add an answer well beyond the suspected buffer size. Count characters
   delivered in the first 250 ms **after first text** and time the rest.
   A similar initial character count followed by gradual delivery suggests
   a held prefix, not a wait for completion. For Claude 5.5, independent
   reports suggest testing around 2,100 characters; measure it on the
   target route rather than assuming a fixed threshold. A documented pause
   before a progress update doesn't explain a delayed final answer by itself.
3. Report median first text → completion by length, plus the median of
   per-run first-to-last text spans. For a sentence, emphasize when the
   complete answer is available; for longer replies, also show how soon
   reading can begin. A tiny span is normal for a few tokens. Don't assign
   the whole difference in first-text latency between models to buffering:
   a slower completion also costs time even without a typing animation.

## Telling a provider stall from thinking time

A long silence before first content looks like slow thinking. Check that
before you blame effort, because no effort change fixes a stall.

1. Split the slow turn per model call from the service's per-call timing
   log, such as `webapp_agent_model_stream_timing` (`first_content_ms`,
   `duration_ms`), grepped from the pod logs by session ID. Compare the
   silence with the call's output tokens: a few hundred tokens after 30 s
   of silence is not a decode rate, because unstalled Claude calls run
   at 70+ tokens a second.
2. In a raw-HTTP probe, time the response headers separately from the
   first SSE event, and use a single attempt with no SDK retries. A stall
   holds the headers, hits low effort at normal output size, and then
   streams normally. On Bedrock Runtime, stalls cluster near 30 s and
   60 s.
3. Compare routes for the same model, such as Runtime `us.`, Runtime
   `global.` and Mantle in-Region. Send about 14 short low-effort calls
   per route, interleaved across routes: some one at a time and some in
   bursts of four. Count calls over 15 s per route.
4. Check production with CloudWatch `AWS/Bedrock` `TimeToFirstToken` on
   the `ModelId` the code calls (the `us.` profile ID), using
   `get-metric-statistics --extended-statistics p95 p99` per week to see
   the trend. The p99 also includes genuine long thinking, so treat it as
   a floor on the stall rate, not a measurement of it.
5. Before you propose moving to another route, read the git history of
   the route choice (`git log -S` on the base-URL setting). A route can be
   off-limits for quota or data-residency reasons. Send fixes that touch
   every call, such as hedging a stalled request to a second route, as
   their own issue, not as part of a modes branch.

Measure in the users' language too. For the same answer, Hebrew cost
Claude about 1.6 times the output tokens and about 3 times fewer
characters a second than English.

## Finding where agent turns spend their time in production

Before ranking speed levers for a mode, measure where its turns spend
their time in production, over about a week of the mode's model:

1. From the per-call timing log (`webapp_agent_model_stream_timing`),
   sum `first_content_ms`, `duration_ms - first_content_ms` and
   `inter_call_gap_ms`, grouped by iteration (it starts at 1). These give
   the waiting, generating and tool-execution shares. A steady
   first-content time on every call means each extra round costs a full
   wait, and the first call's input tokens set the floor for that wait.
2. From the turn log (`webapp_agent_turn_usage`), bucket turns by
   `iterations` and compare the p50 and p90 of first text and of stream
   end. The step between buckets is the cost of one more model call.
   First text close to stream end means users see nothing until the end.
3. From the tool-round log (`webapp_agent_tools`, multivalued
   `tool_names`), count rounds and single-tool rounds by
   `MV_FIRST(tool_names)`. A tool that is almost always called alone,
   round after round, such as one edit proposal per paragraph, shows that
   batching is the opportunity. That log has no session ID, and the
   query is slow, so keep it to about three days and allow 150 s.
4. Rank levers by the measured cost, loop changes first because they
   leave the model's reasoning alone. Examples are batching independent
   tool calls, prefetching the lookup that turns usually start with, and
   running read-only tools concurrently. Then consider per-turn effort,
   perceived latency (thinking summaries or progress updates), fewer
   input tokens with a pre-warmed cache, and hedging stalls, which only
   moves the tail. Anthropic's latency cookbook
   (platform.claude.com/cookbook/latency-optimization-latency-optimization)
   measures each lever's p50, p90 and accuracy effect. Probe any vendor
   lever, such as fast mode or a display or effort beta, on the proxy
   first (step 4 of the skill): a proxy can reject it as an extra input.
5. Give each lever its likely saving, its quality risk and the smallest
   experiment, such as a tool-description change replayed on captured
   turns, and recommend one to start.

## Breaking down a sub-agent tool's time in production

Before proposing a cheaper variant of a slow sub-agent tool, such as a
quick search depth, split its prod time rather than guessing:

- Take the per-tool distribution from the tool-execution log events,
  then sample traces: the OTel trace ID is the Langfuse trace ID, and the
  tool's span holds one generation per sub-agent model call with latency,
  first-token time and token usage.
- Report setup before the first model call, model calls per tool call,
  model time per loop, non-model time (duration minus model time) and the
  final call's input and output tokens. Wrapper overhead is usually
  near zero; extra loops and long final answers are the cost.
- Regress the final call's duration on output and input tokens to
  separate writing time from hosted-search time, since traces do not
  record hosted web-search calls; say that split is inferred.
- Count parallel calls per turn: the user waits for the slowest one.
- Compare with one direct hosted-search call at low effort and one
  search, to bound what a quick variant could reach.

## Pitfalls

- Answer every `tool_use` block in a response with its own `tool_result`:
  higher effort makes parallel calls, and answering only the first one
  returns 400 for that configuration alone.
- Save each answer's text with its timings: the quality read, such as a
  model emitting citation markup for pasted text, needs the answers, and
  rerunning to get them costs another paid run.
