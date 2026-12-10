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
6. Bob also judges prompt variants by hand, for qualitative feel, in
   the local web app. Give him a local-only prompt switch: variant
   files in a folder beside the service's prompt, read fresh on every
   turn so an edit needs no restart, chosen by a dev-only composer
   picker that sends the name with each request, plus a dev-only
   Regenerate button on the latest answer that reuses the chat
   library's existing regenerate or retry path. Fall back to the
   default prompt for an unknown or path-like name and log a warning.
   List variants through an API endpoint rather than a client-side
   file glob, so new files appear without rebuilding the client. Keep
   it out of PRs as a saved patch in the replay directory. Confirm it
   end to end in the browser: send, switch variant, Regenerate, and
   check the service log shows the variant arrived. For his test
   chats, write plausible synthetic chats modeled on the production
   case mix, never customer data, ending on an unanswered user turn.

Keep captured requests in the owner-only replay directory; they hold
customer documents and chats. Keep cleanup that should not change
behavior in a separate change from edits meant to change it, so each
can be measured against its own baseline."))
