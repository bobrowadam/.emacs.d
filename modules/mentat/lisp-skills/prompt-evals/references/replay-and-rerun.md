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

Harvey Labs eval (research-py `evals/harvey_labs`, README there):
- It grades `.docx` deliverables built from attached documents, not
  chat answers, so it catches regressions in document work after a
  prompt cut but cannot show shorter or more focused answers; pair it
  with the chat replay pairwise judge for that. It never uses library
  search, so it does not test knowledge-tool changes.
- Run `scripts/run_harvey_labs_eval.py --pilot` (3 tasks, 130
  criteria) before `--all` (20 tasks, 1,121 criteria; one Sonnet judge
  call per criterion); score with `score_harvey_labs_eval.py
  --dry-run` first. Start the run as a kernel job with `:heartbeat`.
- Pass `--runs-root` outside the repo, such as
  ~/bradwell-evals/harvey-labs; files written under the service tree
  make Skaffold redeploy and kill the run.
- The runner drives whatever the stack serves; it has no prompt
  switch. Confirm the pod's prompt file hash matches the branch before
  starting, and run the baseline with Skaffold pointed at a clean
  `origin/main` worktree. The two redline tasks fail by design in both
  arms.
