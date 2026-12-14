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
   short quality read of the saved answers.

## What to measure

- From the raw stream: time to the first `content_block_start` or delta
  (first token, thinking included), time to the first `text_delta` (first
  visible text), and total time.
- Output tokens from `usage.output_tokens`. Claude 5 models report
  reasoning tokens in `usage.output_tokens_details.thinking_tokens`; use
  that rather than estimating with the count endpoint, which can return no
  count on a proxy.
- Decode speed as output tokens / (total − first token): it separates a
  faster model from one that simply writes or thinks less.
- For tool turns, sum time and tokens over every model call until the
  model stops calling tools, and take first text across calls.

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
- After a tool result, the final text can arrive as one burst at the end
  while thinking streams, so first text ≈ total for tool turns. Report it
  as observed and check production traces before relying on first-text
  time for tool turns.
- Save each answer's text with its timings: the quality read, such as a
  model emitting citation markup for pasted text, needs the answers, and
  rerunning to get them costs another paid run.
