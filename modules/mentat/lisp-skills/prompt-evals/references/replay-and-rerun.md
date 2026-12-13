## Check existing coverage before proposing a new eval

1. Identify the behavior and the observable pass criterion. Inventory the
   target ref, not just the current checkout. From the repo root, use
   `git ls-tree -r --name-only origin/main services/research-py | rg 'eval|benchmark|retrieval_quality'`.
   Report branch-only harnesses separately. Check standalone scripts and
   integration tests as well as the eval packages.
2. Read the runner and scorer. Distinguish what the runner exercises from
   what the scorer verifies: replaying a turn and recording calls does not
   grade whether the right file was selected. Check which inputs, tools and
   surfaces the runner supplies. For example, a web search suite may grade
   search decisions and cited sources, while an Outlook injection check
   can inspect requested actions without executing them or saving memories.
3. Match each case to a scored check before claiming coverage. Separate
   general chat regression tests from specialist suites, hand-tested cases
   and proposed cases in notes. Report gaps without starting a paid run.

## Capture and rerun

1. Replay real turns once on the local stack, with a local-only patch
that saves each turn's final model request: system prompt, messages,
tool results, tools and settings. Hook every provider path the cases
use, such as Claude and OpenAI; a hook on one path silently skips
turns that production routed to another model. After the replay,
check that every case has a saved request and report the gaps.
Expect seeding, mostly uploading and indexing each case's files, to
dominate replay time; start it as a background job and keep working.
2. Rerun the saved final requests with only the system prompt swapped,
straight against the model endpoint, without the stack. Each
comparison then takes about a minute. Run it with the project's
environment, and copy any endpoint variables, such as a Bedrock
Anthropic base URL, from the deployed service's environment; the
client refuses to start without them.
3. Rerun the unchanged baseline prompt first and compare it with the
live replay, so the rerun is known to reproduce production. Run each
variant at least twice per case to see run-to-run variance before
reading a difference as an effect.
Put every variant Bob has discussed in the variants folder, each
built from the current prompt, so a picker choice differs only in
the rules under test; diff each against the current prompt before
telling him what it changes.
4. Judge by reply length per case and by a side-by-side judge. A
behavior-neutral cleanup passes when lengths stay within run-to-run
variance and the judge prefers neither prompt.
5. Remember the limit: a final-request rerun only changes the wording
of the last reply. Test changes to tool guidance, which alter what
the agent searches or calls, with full replays.

Bob optimizes eval work for delivery speed across a series of
iterations (prompt, tool schema, thinking-mode toggle). Prefer one
repo-committed single-call harness: a case is a frozen request at a
decision point, and each variant is one model call. Final call (after
the last tool result) tests answer style, with `tool_choice: none`
so every call answers, logging how often `auto` would call a tool;
first call (after the user message) tests tool-schema changes by
checking the chosen tool and args against the case's expected call,
with no judge. Build cases as synthetic JSON committed next to the
code from the open test library, using real turns only for the mix
of question types: customer-derived or S3-hosted data adds approval
and credential steps to every run. Keep full replays and Harvey as
occasional pre-merge checks, and do not hold a PR for a new harness.

For the final-call harness, use a checkout containing
`research_py/evals/final_call/` under research-py (README there): `scripts/final_call_eval.py
run REF --name N`, then `compare BASE CAND`. Using it:
- Run it from the research-py directory with `uv run`, CI's dummy
  pytest environment (`bradwell-dev::pytest-environment` on
  ci-checks.yml) plus `BEDROCK_API_KEY`,
  `BEDROCK_RUNTIME_ANTHROPIC_BASE_URL` (answers) and
  `BEDROCK_RUNTIME_OPENAI_BASE_URL` (judge) copied from
  `deploy/research-service`; settings validation fails at import
  without the dummy env.
- Keep only cases where the model answers: with tools off, a model
  that wants another tool ends with no text (`no_answer`). A finished
  document, truncated search, failed edit or capability question does
  this every time; move such cases to a first-call eval.
- The pairwise judge counts extras the longer answer added as
  "essential points lost" for the shorter one. Read the worst cases'
  answers before reporting losses, and report the judge numbers with
  that caveat. It sees no tool results, so it cannot tell required
  points from additions. Bob weighs your own reading of the answers
  over the judge's: read the cases a change targets, and the cases it
  could hurt, and lead the report with that reading.
- Run 3 repeats per variant; two variants plus judge take about
  5 minutes and cost cents for the judge.
- Test each wording variant as a scratch commit: commit it on top of
  the branch, save its SHA, `git reset --hard` the branch back, then
  `run SHA --name rem-x`. The harness reads the prompt from the ref,
  so the worktree stays clean, several variants run in parallel jobs,
  and the winner is cherry-picked onto the branch.
- Beside the judge, compute style numbers from each run's
  `results.jsonl`: median words, answers with lists, answers ending
  in `?`, word counts of the single-issue cases, and paragraph counts
  of the case the change targets. Report them for main and the
  previous step as well as the variant.

For a change aimed at answer length, focus or style, use the
final-request rerun, never a full replay: a replay re-uploads and
indexes every case file per repetition, which Bob calls wasteful
when only the final call's wording is under test. Adapting the
private rerun script (`R/tools/rerun_final.py`) for a new comparison:
- The captures hold the prompt as of capture time. Swap in main's
  current prompt for the baseline arm, not the captured one.
- A per-turn reminder belongs on the user's own newest message, as
  the product's `append_to_last_user` does; in a final request the
  trailing user-role messages are tool results, so check the
  function before placing it.
- Write `runs/DATASET/RUN_ID/results.jsonl` with `case`, `repeat`,
  `status: "ok"` and `answer`, so the repo's judge script and style
  metrics read it unchanged. Report cases where the final call asks
  for a tool instead of answering separately rather than judging
  them.

Before proposing a chat replay judge run, list the dataset's earlier
runs under the replay root's `runs/<dataset>/`: read each
`config.json` for its git SHA and label, and `results.jsonl` for how
many cases ran. Compare that SHA with `git log SHA..origin/main` on
the prompt files; if main's prompt changed since, rerun the baseline
rather than reuse it. Prefer the whole dataset to a `--cases`
subset: with about six pairs, order flips turn a third of verdicts
into ties.

Running a chat replay (`scripts/run_chat_replay_eval.py --root R
DATASET RUN_ID --deployment-label LABEL --private-stack-confirmed`,
with `PYTHONPATH=.` and `PYTHONDONTWRITEBYTECODE=1`):
- Before a customer dataset, set `BACKGROUND_MEMORY_ENABLED=false`
  and `LANGFUSE_TRACING_ENABLED=false` on deployment/research-service
  and wait for the rollout; check them with `printenv` in the pod.
  The change restarts research-service, so never make it while
  another eval, such as Harvey, is streaming: queue the replay as a
  job that waits for that job to finish. Restore both after the last
  replay.
- After a local stack reset, the runner stops with "File cache
  belongs to a different local stack": its upload cache under
  `R/local/DATASET` names the old user. Move that directory and the
  failed run's directory aside into a dated `stale-local-*` folder
  and rerun; the first run then re-uploads every file, so expect the
  slow end of the time estimate. Do not run the purge script for
  this: it also deletes the frozen dataset.
- Estimate cost from earlier runs' `estimated_cost_usd` in
  `results.jsonl`; a length-v1 case costs about $0.45 per replay.
  The runner defaults to `--repetitions 3`: pass the count
  explicitly and multiply the estimate by it.

Reading a one-run pilot: report which criteria flipped between arms
per task, not just pass rates. When one task carries the whole gap,
call it no regression rather than an improvement, since a different
scope choice in a single run swings dozens of criteria; claiming a
gain needs the full set, ideally twice. Read a sample of failing
verdicts' reasoning too, since the judge sometimes fails a criterion
its own reasoning satisfies.

Harvey Labs eval (research-py `evals/harvey_labs`, README there):
- It grades `.docx` deliverables built from attached documents, not
  chat answers, so it catches regressions in document work after a
  prompt cut but cannot show shorter or more focused answers; pair it
  with the chat replay pairwise judge for that. It never uses library
  search, so it does not test knowledge-tool changes.
- Run `scripts/run_harvey_labs_eval.py --pilot` (3 tasks, 130
  criteria) before `--all` (20 tasks, 1,121 criteria; one Sonnet judge
  call per criterion); score with `score_harvey_labs_eval.py
  --dry-run` first. The pilot takes about 12 minutes of agent time,
  tasks run serially, plus about a minute of parallel scoring; the
  redline task alone takes about half of it. Start the run as a kernel job with `:heartbeat`.
- Beyond the pilot, pick tasks with `--task` for the question asked:
  `non-disclosure-agreement-term-negotiation` is the only task graded
  on the chat answer, and a second plain draft such as
  `offer-letter-to-employment-agreement` checks whether a draft-task
  gap repeats. The analyze and review memos largely repeat each
  other, and `draft-term-sheet-to-lpa-edit` is a redline whose 113
  criteria fail in both arms.
- Pass `--runs-root` outside the repo, such as
  ~/bradwell-evals/harvey-labs; files written under the service tree
  make Skaffold redeploy and kill the run.
- The runner drives whatever the stack serves; it has no prompt
  switch. Confirm the pod's prompt file hash matches the branch before
  starting. For the baseline, check out main's versions of only the
  changed product files (`git checkout origin/main -- FILES`, saving
  the list), wait for the research-service rollout, compare pod and
  file hashes, run, then restore with `git checkout HEAD -- FILES`;
  restarting `task dev` from another worktree deletes the local
  namespace and its test chats. The two redline tasks fail by design
  in both arms.
- Run both scripts with `PYTHONDONTWRITEBYTECODE=1`. The scorer
  imports research-py settings and calls the judge through Bedrock,
  and the worktree has no `.env`: pass only the child the keys from
  `k8s/overlays/local/.env.local` (OPENAI_API_KEY, ANTHROPIC_API_KEY,
  BEDROCK_API_KEY, the base URLs, DB_PASS), set
  `GOOGLE_VERTEX_USE_ADC=true` and a placeholder
  GOOGLE_VERTEX_PROJECT, and copy BEDROCK_RUNTIME_ANTHROPIC_BASE_URL
  from `kubectl exec deploy/research-service -- printenv`. Without
  that URL every criterion is ungraded with "Bedrock configuration is
  required"; the dry run does not catch it, so check the first
  verdicts in scores.jsonl before waiting on the job.
