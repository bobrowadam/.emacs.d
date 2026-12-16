# Single-call context tests

Test a change to what the webapp agent reads, such as a reminder or how
retrieved text is placed, by replaying the exact request at the decision
point instead of running the orchestrated eval.

## Procedure

1. **Capture the real requests.** Langfuse doesn't record the model input,
   so dump it locally. In the deployed worktree, add a temporary block just
   before `messages.stream` in
   `services/research-py/research_py/core/llm/anthropic_adapter.py` that
   writes `kwargs` with `json.dump(..., default=str, ensure_ascii=False)` to
   `/tmp/DIR/<time_ns>.json` when that directory exists. Wait for the pod log
   to show the reload, create `/tmp/DIR` in the pod, and rerun only the
   probes under test through the eval runner. To capture without paying
   for the turns, have the block raise right after the dump while a flag
   file such as `/tmp/DIR-abort` exists: each probe then ends in an error
   turn within seconds, after compaction has run. Copy the dumps out with
   `kubectl -n bradwell exec POD -- sh -c 'cd /tmp && tar cf - DIR' | tar xf - -C DEST`,
   delete them in the pod, and revert the edit right away. Then confirm
   `git status` shows only your intended changes, because the dump must
   never reach a commit.
2. **Pick each probe's first call.** Use the dump whose last message is
   the user's, whose first text block is the probe's question, and which
   has the fewest messages. Later dumps of the same turn already carry the
   agent's own tool calls.
3. **Build the base request.** Take `system`, `tools`, `model`,
   `thinking` and `output_config` from the dump. To compare against
   another run's data, replace the `<conversation_checkpoint>` block with
   `render_checkpoint` of that run's checkpoint. Drop `tool_result` blocks
   that lead the user message. When verbatim turns are kept, the previous
   turn's results start the message, and without their `tool_use` the API
   returns 400 "unexpected `tool_use_id`".
4. **Run tools in-process.** Subclass `ConversationClient` and override
   `_fetch` to read the stored messages from the local database, so search
   and recall run without chats-service. Stub every other tool with an
   "unavailable in this replay" error, cap the loop at about six rounds,
   and note which probes tried a stubbed tool, since their answers lose
   that source.
5. **Vary one element.** Always include today's context unchanged as a
   variant. It is the baseline at the same noise level, and the run that
   picked the failing probes is not. Run each variant about three times.
   Record the tool calls and which turns the agent opened, compared with
   the turns that hold the missing fact. Grade with the eval's grade prompt
   against the full-history control, in parallel threads.

Call Bedrock with `anthropic.AsyncAnthropicBedrock(aws_profile="bradwell-dev",
aws_region="us-east-1")`, from `services/research-py` with the
environment that importing `research_py` needs. A call with a context of
about 60K tokens costs about $0.30 on Opus, so give the total before
running: probes × variants × repetitions × that cost.

## Benchmark the whole probe set

One eval run can swing by as much as the effect under test, such as a
few probes of fifty. To measure the real gap and test fixes against it,
replay every probe in this harness:

1. **Capture twice.** Capture each probe's first call with the feature
   on and again with it off, for compaction by raising the trigger.
   Restore the code and check `git status` afterwards. Sessions whose
   history exceeds the model's context cap still compact with the trigger
   raised, so they have no ceiling; compare variants only on the probes
   every variant ran.
2. **Check the rebuild first.** Rebuild today's design from the stored
   messages and check that it reproduces the captured request exactly:
   system prompt, record, checkpoint turn IDs and messages. Then variants
   such as "keep the last N turns whole" need no new capture or
   compaction run. Take whole turns from the feature-off capture only
   when its turn count matches the stored turns, since the two can differ
   by a turn.
3. **Run the ceiling, today's design and each fix** about three times
   each, as a kernel job that runs, grades and reports.
4. **Keep the cache warm.** Strip the captured cache marks, mark the end
   of the shared history and the end of the request, and run one answer
   per session and variant before the rest, so they read its cache. The
   full-history ceiling then writes each session's history once.
5. **Estimate cost from a smoke run** of two probes across all variants,
   not from characters per token: Hebrew histories and search results
   ran about twice a four-characters-per-token estimate. Give the total
   before the full run.

## Reading the results

- **The baseline variant measures the noise.** A probe that failed in
  one eval run often passes on some replays of its own context. Attribute
  a failure to placement or reading only if the unchanged variant keeps
  failing.
- **A probe that fails in every variant isn't about placement.** Check
  whether the missing fact was even shown, and whether the answer states
  a status, such as open or agreed, that a later turn changed.
- **Report the cost of each variant from its usage.** A variant that
  shows less text can match quality at a lower cost.
- **Report correct answers per rep.** Their spread across reps is the
  noise. List each probe's correct reps per variant, such as 2/3, where
  variants differ.
- **Count wrong and not-found answers apart from partial ones.** A
  variant with a few more correct answers and new wrong ones, such as
  saying something was never drafted, is worse, not better.
