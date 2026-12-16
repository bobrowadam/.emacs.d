# Evaluating changes to chat answer style

For prompt or API changes meant to change how the webapp agent answers,
such as length, focus or formatting.

## Order Bob expects

1. Research how other assistants handle the behavior (Anthropic's and
   OpenAI's prompting guides and published system prompts, SolveIt,
   Harvey, legal-writing guidance) and write a definition of a good
   answer before proposing a fix. Never treat a proxy such as "shorter"
   as the goal: Bob rejects it, and every source fits the answer to the
   question rather than minimizing it.
2. Build a small, fast quality eval before changing any prompt, so each
   change can be checked for lost substance while iterating.
3. Score both quantitatively and qualitatively: automatic metrics, an
   LLM judge, and a blind human A/B review by Bob.
4. Run a baseline, then each candidate fix separately, so each effect can
   be attributed.

## Dataset

- The chat replay pipeline (`research_py/evals/chat_replay`, README there)
  rebuilds real prod sessions locally: history, files at their S3
  version, and the pending message. Use it rather than inventing cases.
- Select turns that show the behavior under test, such as short
  questions with long replies. The standard `select.sql` stratifies by tool
  use, so its sample can barely show a style problem; check the frozen
  set's prod answers with the style metrics before running a baseline.
- Prod stores no tool results and Langfuse model-call generations hold
  only usage, so a turn's final model call cannot be rebuilt from prod.
  Each prompt variant needs a local replay, unless the baseline run saves
  final-call requests locally.

## Scoring

- `scripts/judge_chat_replay_eval.py --root R DATASET BASE CANDIDATE`
  (`BASE` may be `production`) gives style counts, a blind pairwise
  judge and a blind Markdown review sheet with a separate key.
- Judges favor longer, more formatted answers: tell the judge length is
  not a merit, judge each pair in both orders, and count an
  order-flipped preference as a tie. Score LeMAJ-style: points of
  substance, which are essential, which each answer has, plus filler.
- Use `gpt-6-luna` as judge, without fallback, when most answers come
  from Claude, to avoid self-preference.
- Sanity-check a new judge before trusting it: an answer against itself
  should tie with no points lost, and against a truncated copy should
  lose essential points when the cut removed substance.
- Keep judge caches under `<root>/runs/<dataset>/` so the purge script
  deletes the customer text they hold.

## Running research-py eval code outside the cluster

Run from `services/research-py` with `PYTHONDONTWRITEBYTECODE=1`,
`PYTHONPATH=.:../common-py` and `uv run --all-extras` (the worktree's
venv sits at the repository root). Export the CI dummy env from
`(bradwell-dev::pytest-environment WORKFLOW-TEXT)` so settings validate,
and for Bedrock-served OpenAI models add `BEDROCK_API_KEY` and
`BEDROCK_RUNTIME_OPENAI_BASE_URL`, read with `kubectl -n bradwell exec
deploy/research-service -- printenv VAR` into the child's environment
only.
