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

Before proposing a chat replay judge run, list the dataset's earlier
runs under the replay root's `runs/<dataset>/`: read each
`config.json` for its git SHA and label, and `results.jsonl` for how
many cases ran. Compare that SHA with `git log SHA..origin/main` on
the prompt files; if main's prompt changed since, rerun the baseline
rather than reuse it. Prefer the whole dataset to a `--cases`
subset: with about six pairs, order flips turn a third of verdicts
into ties.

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
