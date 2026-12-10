(defpackage #:prompt-evals
  (:use #:cl)
  (:documentation "Measure how a system prompt change affects an agent's replies.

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
4. Judge by reply length per case and by a side-by-side judge. A
   behavior-neutral cleanup passes when lengths stay within run-to-run
   variance and the judge prefers neither prompt.
5. Remember the limit: a final-request rerun only changes the wording
   of the last reply. Test changes to tool guidance, which alter what
   the agent searches or calls, with full replays.

Keep captured requests in the owner-only replay directory; they hold
customer documents and chats. Keep cleanup that should not change
behavior in a separate change from edits meant to change it, so each
can be measured against its own baseline."))
