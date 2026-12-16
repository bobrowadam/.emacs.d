# Prompt-cache reuse and input-token counting

Use when a cache hit rate or a token estimate looks wrong for one model
family behind a proxy such as Bedrock.

## Probing which prefixes a cache reuses

Send three requests with a fresh nonce at the start of the instructions,
so no earlier run warms the cache, and a prefix of several thousand
tokens. Read `input_tokens_details.cached_tokens` (OpenAI) or
`cache_read_input_tokens` (Anthropic) on each:

1. A: the base request.
2. B: A plus an appended message (an in-turn extension).
3. C: the same long prefix as A, but changed in A's last few tokens, such
   as a per-turn context block dropped or rewritten (the next turn).

A hit on B with a miss on C means the cache only reuses whole earlier
requests, not their prefixes at block boundaries. Any per-turn text that
a later turn drops or rewrites then makes every turn start miss, even
when the instructions and tools are unchanged. Confirm a fix by sending C
again with A's last message replayed verbatim. Also test the same
instructions with a different first message, and a fixed
`prompt_cache_key`, so routing is ruled out.

Bedrock's OpenAI Responses surface behaves this way for GPT-5.6 and
later in its default implicit mode: only strict extensions read the
cache, and `prompt_cache_key` changes nothing. Its explicit breakpoints
fix it, like Anthropic's `cache_control`: add
`"prompt_cache_breakpoint": {"mode": "explicit"}` to an `input_text`
block (Responses API only; Converse has no explicit caching for these
models). See the AWS prompt-caching guide's GPT-5.6 section. Measured
on gpt-6.1-terra:

- A breakpoint on the newest user message's persisted text, before the
  appended per-turn block, lets the next turn read up to it (8,433 of
  8,471 cached).
- A request finds an earlier breakpoint only within a short lookback
  (hit with 5 message pairs between, miss with 10), so also mark the
  previous turn's user message on each request; that hit after 30 pairs.
- The top-level `instructions` string takes no breakpoint. To cache the
  instructions alone across different first messages, send them as a
  `developer` message with a breakpoint (6,028 of 6,038 cached).
- Content after the previous turn's per-turn block, such as that turn's
  tool calls and reply, can't be reused once the block is dropped.

At most four cache writes per request; writes bill at 1.25x input.

To tell a proxy limit from a vendor limit, run the same script against
the vendor's direct API with the product's own direct key. OpenAI's API
read the cache up to the end of `instructions` on C and on a different
first message, but not into an identical first user message, so even
direct access does not reuse history at turn start once the last message
changes. A project key bound to a data region answers 401
`incorrect_hostname`; use the regional base URL the error names, such as
`https://us.api.openai.com/v1`.

## Changing reasoning effort between turns

Before letting a user switch effort mid-conversation (such as response
modes), probe it: turn A at one effort, turn B extending A at another,
and a control B at the same effort. On Bedrock, Claude Opus 5.5 and
Sonnet 5.5 with adaptive thinking read A's whole prefix on B after any
effort change. OpenAI gpt-6.x on Bedrock read nothing on B once effort
changed, while the same-effort control hit, so an effort switch costs one
fully uncached turn there. Pin effort per conversation on OpenAI models,
or accept that cost in the design.

## Weighing fixes for turn-start misses

Try explicit breakpoints first where the provider has them (above).
Under whole-request reuse, any per-turn text near the end of the prompt,
such as a working-context block or a turn reminder, has only two
outcomes: it stays in history verbatim for every later turn, or the next
turn starts uncached. Present both costs when proposing a fix:

- Replaying each turn's block verbatim keeps state snapshots (date,
  current file, file lists) and one-shot directives repeated across the
  history until compaction. Bob treats that as a response-quality risk,
  not just a token cost, so lead with it rather than burying it.
- Sending only changed fields shrinks the repetition, but it breaks text
  meant to recur, such as a reminder that must sit at the end each turn.
- A warm-up request avoids both: when a turn ends, send the saved history
  exactly as the next turn will replay it, with no per-turn text and a
  minimal output cap. The next turn then extends that request and reads
  the cache (verified on Bedrock's OpenAI surface: about 99% of the
  prefix). History stays clean, so there is no quality risk, and time to
  first token improves. It costs more, not less: the warm-up is billed
  uncached, the warm-up after a chat's last turn is wasted, and the turn
  after a compaction still misses. Build the warm-up through the same
  history path as a real turn, because any byte difference loses the hit.
  Probe it with the three-request script above: A (turn with block),
  W (clean history plus the reply), C (W plus a new message with its
  block); expect a miss on W and a hit on C.
- Before recommending any of these, check other open branches that add
  per-turn text to the newest user message: they would accumulate too.
- Report the cost of leaving it: uncached turn-start input tokens and the
  added time to first token, from production usage logs.

When the trade-off is unsettled, ship any independent fix in the same
issue separately and leave the cache fix open with the measured cause.

## Wiring explicit breakpoints into a product adapter

1. Before adding placement logic, grep the message builder for cache
   marks it already sets on provider-neutral blocks, such as Anthropic
   `cache_control` on canonical messages. A second provider's adapter
   often just drops them; the fix is translating each mark into that
   provider's field, gated to the surface that accepts it (Bedrock only,
   not the direct API).
2. Compare the adapters side by side for what each caches: system
   prompt, tools, messages. A gap where one provider caches the system
   prompt and the other sends it in an uncacheable field is a parity bug,
   not an optional extra, so present it as part of the fix.
3. Trace where the host renders the compaction summary. If it appends a
   checkpoint to the system prompt, put the breakpoint on the stable
   `developer` prefix and the checkpoint in a second unmarked `input_text`
   block of that message. Verify that concatenation preserves the original
   text and that the marked block is identical before and after compaction.
   Count all marks against the provider limit, including other callers'.
4. Keep the token estimate on the same request builder so it still
   counts text moved out of `instructions`.
5. Unit-test the request shape on both surfaces, then verify live by
   calling the adapter itself on dev, not a raw-SDK probe: turn 1, the
   next turn's start with the previous message re-marked, then rewritten
   history with the checkpoint in its actual location. Keep one nonce at
   the start of the stable prefix across all three calls. Changing only
   history gives false confidence if compaction also changes instructions.
   Expect cache writes on turn 1, nearly the whole shared prefix read on
   turn 2, and the stable system prefix read after compaction.
6. Leave untested placements, such as a breakpoint on tools, out of the
   change and name the gap in the PR.

## Measuring turn-start reuse in production

1. Filter to the first model call of each turn with recorded usage. Later
   calls extend the request and can hide a complete turn-start regression.
2. Split by model and compare like cohorts before and after deployment.
   Count a start as warm only with a known previous turn inside the cache
   TTL and no intervening compaction. For cross-model comparisons use a
   common window no longer than the shortest TTL. Keep unknown gaps, idle
   starts and post-compaction starts separate.
3. If the query engine cannot look back by session, log the gap and
   compaction flag at turn start. Measure from the previous reply's finish
   to the current call's start, not from an assistant placeholder created
   before generation. Flag a newly rewritten history, not the continued
   presence of a saved checkpoint.
4. Report both positive cache reads / eligible calls and summed read tokens
   / summed total input tokens. A system-only hit can mask lost history
   reuse. Check first-content latency alongside both. Backtest alert
   thresholds over a representative week with a minimum sample per model.

## Sizing Bedrock throughput for a model switch

1. Match the actual route, account and source Region. Run `aws service-quotas
   list-service-quotas --service-code bedrock --profile PROFILE --region REGION
   --page-size 100 --query 'Quotas[].[QuotaName,Value]' --output text` and
   filter for the destination model. For `us.` use cross-region TPM, not
   global or Mantle. Don't sum unrelated models against a model-specific
   quota. Check the model card's output burndown and the [quota rules](https://docs.aws.amazon.com/bedrock/latest/userguide/quotas-token-burndown.html):
   final Runtime usage counts uncached input + cache writes + weighted
   output, not cache reads. Admission reserves input plus the output cap,
   so concurrent starts can throttle even below the final minute estimate.
2. Discover `AWS/Bedrock` dimensions with `aws cloudwatch list-metrics
   --namespace AWS/Bedrock --metric-name EstimatedTPMQuotaUsage` in that
   account and Region. Use the exact `ModelId` alone for the aggregate;
   adding ProjectId or ContextWindow breakdowns again double-counts traffic.
   Query `EstimatedTPMQuotaUsage`, `Invocations` and `InvocationThrottles`
   with `aws cloudwatch get-metric-data`, `Period=60`, `Stat=Sum`, for
   the last 14 complete days or a rolling 14 days ending five minutes ago.
   Use four series per batch (80,640 possible points); merge pages by ID
   and timestamp and requery smaller windows for unresolved `PartialData`.
   Confirm usage coverage against invocations before treating gaps as idle.
3. Align source and destination by minute before taking peaks. For each
   adoption fraction estimate `destination[t] + fraction * source[t]`;
   adding independent peaks assumes the busiest minutes coincide. Label
   equal quota use per migrated workload as an assumption. Adjust for
   measured differences in cache hits, tokenization, output weights and
   calls per turn when available. Report active-minute p95/p99, peak as a
   share of the applied limit, throttles and projected peak headroom.

## Checking a token counter or estimate

- Call the provider's count endpoint with raw HTTP once and read the body.
  A proxy can answer 200 with an error body (Bedrock's OpenAI surface
  returned `UnknownOperationException` for `/responses/input_tokens/count`),
  which the SDK reports as `input_tokens=None` rather than an error.
- Compare a character estimate with the real `usage.input_tokens` from one
  cheap call (`max_output_tokens=16`, low reasoning) using the product's
  real tool definitions, once with non-English content and once with
  English.
- Serialize with `json.dumps(..., ensure_ascii=False)` for character
  estimates: the default escapes each non-ASCII character as six
  characters, which doubles the estimate for Hebrew and similar scripts.
- To measure real content without sending customer data to a model, export
  the text with the database skill's file export into an owner-only
  directory and count it locally with `uvx --with tiktoken python -I`
  (`o200k_base` for current OpenAI models). Delete the export afterwards.

## Auditing a Claude subscription profile's token burn

1. Confirm the account first: run `CLAUDE_CONFIG_DIR=DIR claude auth
   status` for each profile's directory (it prints email and org), then
   check that running bridge processes carry that directory with
   `ps -axo pid=,command= -E | grep -oE 'CLAUDE_CONFIG_DIR=[^ ]+'`.
2. Filter `DIR/projects/*/*.jsonl` by record timestamp in a stated UTC
   window. Skip synthetic and zero-usage assistant rows. Deduplicate
   `.message.id` globally: one request spans several lines and forks copy
   earlier requests across files. Keep record order and UUIDs for analysis.
   Separate large writes at run start from later calls by project and hour.
   A file's first usage row can be inherited, not a new request.
3. Match Claude `cache_creation_input_tokens` and `cache_read_input_tokens`
   to Pi `cacheWrite` and `cacheRead` in `PI_CODING_AGENT_DIR/sessions/*/*.jsonl`.
   Check timestamps, model and cwd to disambiguate; leave uncertain matches
   unassigned. Split out learning reviews and side conversations by the
   triggering prompt (`<learning_review>` or `<side_conversation>`), not
   markers anywhere in copied history. For start cost, take only the first
   generated reply after each trigger. When a temporary fork has no saved
   Pi usage, match tool-call IDs in its preceding history to the parent's
   Pi branch. Require a unique match beyond any shared ancestry; a working
   directory can host multiple sessions. Report unmatched starts separately.
   Split starts by measured prefix reads, not by new transcript file: a
   new file can still reuse most of the parent prompt.
4. Count actual Pi `compaction` entries, not files starting with a summary.
   Compare `tokensBefore` with the next prompt's input + reads + writes.
   Check the preceding response gap (including before the window), model
   switches, Ledger idle and round thresholds, and Pi's context window
   minus model-specific `reserveTokens`. Native compaction can fire first.
   A locally assembled Ledger tail doesn't incur a model summary call.
5. For successive histories sharing an initial UUID, find the first
   differing user/assistant record UUID. Compare the previous prompt's
   blocks there against the reimported span before the new prompt. Look
   for a dropped reminder even when the system prompt hash is unchanged.
   Report lengths and marker presence, not prompt text. Check bridge sync
   logs before attributing forks to restarts. See `bridge-prompt-capture.md`
   for offline reproduction. Verify live activation by checking persisted
   messages and usage across consecutive turns on the affected provider.
6. Price writes by TTL from `.message.usage.cache_creation` and reads by
   model, not a fixed multiplier. Compare the extra write cost of resetting
   context with the avoided reads per later call. Label API equivalents
   separately from subscription usage; don't sum overlapping savings.

Mentat already receives per-message `cacheRead`/`cacheWrite` over Pi RPC
(parsed in mentat-events.el), so live warnings can use the same split.

## Comparing compaction thresholds offline

1. Find the prior comparison in `todo.org` and saved sessions. Check which
   thresholds it actually tested. Separate sessions that ran under differentn   settings from one trace replayed at several thresholds. Compare liken   workloads by model and profile, and flag changes in tail size or cachen   policy before attributing a historical difference to the threshold.n   A result against raising the threshold
   doesn't rule out savings below it. Remeasure the first prompt and its
   cache writes after a reset: smaller tails shorten the payback period.
2. Use the deduplicated usage above. Preserve branch order, gaps and model
   boundaries. Separate warm resets from idle, manual and unknown resets;
   `tokensBefore` alone doesn't identify the trigger. For suspected earlyn   resets compare it with the last successful same-branch assistant'sn   `input + cacheRead + cacheWrite + output`. Pi estimates trailing entriesn   such as tool results; inspect those before inferring an overcount. Don'tn   rescale SDK counts by a cross-tokenizer ratio. Measure idle time to then   compaction event, not the next reply, and check intervening model changesn   and `mentat-compaction-suggestion` events. A stale-cache reset isn't an   warm threshold crossing; leave ambiguous causes unclassified.n   Check which handlers
   fire mid-run versus between prompts. Don't treat Pi's `keepRecentTokens`
   as retained history when Ledger replaces the whole branch with a tail.
3. Replay observed between-request growth at the current settings first.
   At real resets the size drop isn't negative growth: estimate the missing
   increment from comparable uninterrupted rounds. Model a simulated reset
   using the measured next-prompt size and surviving prefix, not a full
   rewrite. Compare simulated reset counts, reads and writes with actuals;
   report the discrepancy before interpreting small differences.
4. Sweep both sides of the effective threshold, holding idle policy fixed.
   Test sensitivity to reset size, cache survival and unrelated writes.
   Compare total cost including output, not just tokens removed. Report
   extra resets alongside savings. Fixed-work replay can't predict extra
   retrieval, repeated work or quality loss; recommend a reversible trial
   rather than claiming an optimum or a subscription quota saving.

## Checking a bridge session's cache after compaction

1. `cd` into `DIR/projects/-Users-...` before listing: project directories
   start with `-`, so `ls` and `jq` parse an unquoted glob as options.
   Take the newest `*.jsonl`. The bridge starts a new transcript after
   compaction instead of replaying the old history.
2. Print per-assistant timestamp, `cache_creation_input_tokens` and
   `cache_read_input_tokens`, piped through `uniq` (each request repeats
   across lines). Expect one large write on the first request, then reads
   that grow by exactly the previous request's write, with writes about
   the size of the newest tool call and result.
3. To explain why the first request (writes + reads + input) far exceeds
   Pi's compacted count: the count covers only the summary and kept
   messages. Split the first request's user-side text by its section
   headers, such as the summary, skills list and any extension-inserted
   message after the summary, and count characters per section (about 4
   per token). Attribute the rest to the system prompt and tools. Any
   extension message re-inserted after the summary on every request is
   invisible to Pi's count; find its source with `rg` on its header text
   in `pi-extensions/` and check whether it grows with session age.

## Placing injected context without breaking the cache

Use this when designing where pins, goals, reminders or other injected
context go in a Pi request.

1. Keep the system prompt static. Render content that changes rarely,
   such as Ledger pins, at compaction, when the prefix is rebuilt anyway,
   in user-side text such as the compaction summary. Content the user
   marks while it is still in the history should take effect at the next
   compaction: injecting it earlier duplicates it and moves the cache
   boundary. On Claude routes prefer this over a system message (step 3),
   which costs a system-prompt cache write whenever the set changes.
2. Know the two Pi message kinds. An extension's custom message
   (`sendMessage`) always reaches the model as a user-role message on
   every provider (`convertToLlm` in `pi-coding-agent/dist/core/messages.js`),
   so it extends the history and keeps the cache, but needs a label saying
   Mentat wrote it. Only system-role messages depend on the model; the
   Anthropic API has no mid-conversation system role. Check per model whether the installed Pi sends that message natively.
   Read `compat.supportsMidConvoSystemMessages` from
   `pi-ai/dist/providers/data/<provider>.json` with a `node -e` script.
   When it is false, `utils/transcript.js` (`resolveTranscript`) merges
   system messages into the system prompt, so any change invalidates
   the whole prefix.
3. For Claude Bridge, read its `src/` conversion, not Pi's flags. It folds
   every system message into one appended Claude Code system prompt, so a
   changed set rewrites that cached block once. An unchanged set leaves
   it byte-identical.
4. Put bounded per-turn content, such as runtime signals or a repeated
   goal, next to the latest message, once per run rather than per tool
   round. Append it and freeze each copy in a custom session entry keyed
   to its anchor message, as `mentat-runtime-signals.ts` does: replacing an
   earlier copy changes an earlier message, which breaks the cache and
   the bridge's byte-identical history sync. The cost is one copy per run
   kept until compaction, so repeat only short text, such as a goal, and
   leave larger sets such as pins to compaction.

## Explaining a token jump after a Pi model switch

1. Print each assistant request's provider and usage from the session
   JSONL (`select(.type=="message" and .message.role=="assistant")`,
   `.message.provider`, `.message.usage`). Compare the last request on the
   old provider with the first on the new one. If output is small, the
   jump is a recount of the same context, not added content. Check forks
   separately: they cause full cache writes, not larger counts. Session
   names travel in runtime signals, so a rename no longer rewrites the
   system prompt.
2. Measure the split with identical prompts through `pi -p --no-session
   --mode json --no-extensions -e BRIDGE/src/index.ts --no-tools
   --system-prompt '' --append-system-prompt FILE 'Reply with OK only.'`,
   run from `/tmp` with `--agent-dir` set to a temp directory holding
   `settings.json` `{}` and an `auth.json` symlink to the profile's auth.
   Add `claude-bridge.json` `{"provider":{"systemPromptPreset":false}}`
   to a second directory to drop Claude Code's own prompt. This leaves the
   shared bridge config and live sessions untouched.
3. Run a tiny prompt file and a sample (the session's
   `prompt-observability-prompt` `effectiveSystemPrompt` plus some history
   text) on each setup. Total = input + cacheRead + cacheWrite. The tiny
   run gives fixed overhead; sample minus tiny gives the tokenizer ratio.
   Write the runner as a script file: inline jq inside a Lisp string
   loses its quotes and prints empty results.

Measured on claude-bridge/claude-opus-5-5 vs openai-codex/gpt-6.3-astra:
the same content costs 1.66x tokens on Claude; Claude Code's preset adds
about 1.2k and the bridge about 0.9k more. On this sample, equal provider-token
limits cover about 40% less text on Claude. Ledger tail, pin and retrieval
caps use `ceil(text.length / 4)` in `mentat-ledger-core.ts`: they preserve
the same text across providers, though its token cost changes.

Recheck both limits immediately before applying a trial. For each profilenload the installed Pi `SettingsManager.create(cwd, agentDir)` and calln`getCompactionSettings({provider, id})` before and after the edit for thentrial model and unchanged controls. Compare Bob's config with live Emacsn`(getenv "MENTAT_LEDGER_COMPACT_TOKENS")`. To lower one model's trigger,nprefer its Pi reserve over lowering a shared Ledger ceiling. Pi compacts at the
context window minus the model's `reserveTokens` override in the profile's
`settings.json`. The Ledger compacts at the smaller of
`MENTAT_LEDGER_COMPACT_TOKENS` (default 150k) and 50% of the window, so a Pi
threshold above 150k has no effect unless the variable rises too. Set it in
Bob's Emacs config and with `setenv` in the running Emacs. Open sessions keep
their spawn environment until they restart, and `mentat-reload-all` doesn't
change it.

## Triaging a cache-break alert

A "cache break ... (cause unknown)" inbox item can be a false positive.
Print each assistant request's `cacheRead`, `cacheWrite` and `input` from the
session JSONL, in order. It is a real break only if the flagged request's
`cacheRead` falls short of the previous request's full prompt
(input + read + write). If the read equals that prompt, the cache held and
the write is new content: list the tool results between the two requests
and their lengths, and expect a large one, such as a long `git diff`.
`mentat-cache-health.el` flags a write that is a large share of the prompt
without checking the read, so a big tool result early in a session trips it.

## Running probes against a service's settings

Importing a service package to reuse its adapters can run settings
validation. Pass the probe's key under a name the settings don't read
(not `BEDROCK_API_KEY`), so a half-configured provider pair doesn't fail
validation, and set the service's other required variables to dummy
values in the script. For Bradwell's research-py, export the dummy
environment from (bradwell-dev::pytest-environment WORKFLOW-TEXT) to the
child rather than hand-parsing ci-checks.yml.
