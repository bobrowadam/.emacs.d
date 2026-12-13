(defpackage #:prompt-evals
  (:use #:cl)
  (:documentation "Measure how a system prompt change affects an agent's replies.

Bob works in small iterations checked by hand in the local web app
(steps 6 to 9). Propose the replays and reruns below, which take time
and cost money, only once hand-testing gives him a good feeling about
quality, not as the next step after each change.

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
6. Bob also judges prompt variants by hand, for qualitative feel, in
   the local web app. Give him a local-only prompt switch: variant
   files in a folder beside the service's prompt, read fresh on every
   turn so an edit needs no restart, chosen by a dev-only composer
   picker that sends the name with each request, plus a dev-only
   Regenerate button on the latest answer that reuses the chat
   library's existing regenerate or retry path. Fall back to the
   default prompt for an unknown or path-like name and log a warning.
   To test a per-turn reminder, such as a short be-concise line,
   read an optional NAME.reminder.txt beside the variant fresh each
   turn and append it to the newest user message before the request
   is built, reusing the code path that appends the reply-language
   instruction. That keeps it out of stored history, so copies do
   not pile up, and after the cache mark, so it costs only its own
   tokens. Tool results follow it in a tool-calling turn, so repeat
   it after each result, as the language instruction is, if it
   proves useful there. Give the reminder file an extension the dev
   file sync covers, or after each edit copy it in with
   kubectl exec -i deploy/SERVICE -- sh -c 'cat > /app/PATH' < PATH
   and diff the pod's copy: Skaffold
   syncs only the globs it lists, such as .py and .md, so a .txt edit
   silently leaves the old reminder running. A bare be-concise
   reminder cuts filler such as tables, recaps and offers, but not
   extra related points on a short question; say the length for a
   single-issue question in the reminder if that is the target.
   An answer-only-what-was-asked reminder also drops the one unasked
   point a careful lawyer would add, and a clause allowing points
   whose omission would cause real harm does not bring it back: the
   model picks extras by how closely they relate to the question,
   not by stakes, so report that trade-off rather than tuning it.
   Log the chosen variant name, and any reminder text, at info on
   every turn too: when Bob
   asks for a review of his chat, read its turns from the local
   database's message and text-part tables, and only that log tells
   which prompt produced each answer; without it, ask him.
   List variants through an API endpoint rather than a client-side
   file glob, so new files appear without rebuilding the client. Keep
   it out of PRs as a saved patch in the replay directory. Confirm it
   end to end in the browser: send, switch variant, Regenerate, and
   check the service log shows the variant arrived. For his test
   chats, write plausible synthetic chats modeled on the production
   case mix, never customer data. Drive a few turns on the regular
   test account with agent-browser, sending each and waiting for the
   stop button to vanish, then stop and give him the chat URL plus
   next questions shaped for the variant: since Regenerate only
   replaces the latest answer, include one that should get a short
   answer, such as a single yes/no point, so over-answering shows.
   The local stack's start task deletes the local namespace and
   database, so reseed test chats and the test library after any
   restart; references/test-documents.md says where the library's
   files live and how to extend it.
   When he asks for the full prompt a variant produces, render it in
   the service pod with the service's own prompt-building function
   for the test user, and save it to an owner-only file: per-user
   catalogs, memory and checkpoints are appended to the variant file.
7. A direct length rule shortened replies where general advice
   about working in small steerable steps did not: the model reads
   advice to give the most important part first as ordering, not length, and a
   stripped prompt with no length or formatting rule still gives
   full reviews with headings, even to a yes/no question. When
   proposing a length rule, Bob wants it worded first without an
   exact word count, such as one short paragraph for a single-issue
   question, and the formatting rule kept; offer a number only if
   that fails. After a variant shortens replies, check it on review
   and drafting requests too, so it does not cut deliverables.
   A variant that drops most of the prompt also drops the research
   and sourcing rules, so it answers from memory with no research
   calls; judge it on length and focus only, and remember research
   results also lengthen the full prompt's answers.
   When adapting another product's prompt, such as SolveIt's, map
   each rule to the mode it comes from before testing: mixing a
   teaching mode's give-a-step-and-stop rule into a concise mode's
   thorough-for-open-ended rule leaves the model to ignore one.
   SolveIt's modes are system-prompt paragraphs only; per turn it
   injects just warnings, such as missing variables, not style
   reminders.
   Keep the concise mode's closing rule, no follow-up question or
   offer after a factual answer, since dropping it brings back
   'I can draft…' endings. Before attributing a length or latency
   difference to the prompt, read the effective model settings, such
   as the reasoning effort default in the service's settings rather
   than a literal in the adapter, and compare the reference
   product's model: a larger model at higher effort writes longer.
8. When Bob tests by hand and asks you to follow along, find his
   newest chat in the local sessions table and read its text parts
   after each turn; wait for the assistant row, since it appears
   only when the reply finishes. Review each answer for substance
   and for length against the question's shape, then suggest the
   next message and what a good answer to it looks like. For a
   latency question, read the service's per-turn usage log: time to
   first token, time to first visible text, and output tokens
   against the visible words; the gap is hidden reasoning, usually
   the largest share, while the system prompt's size barely matters
   once the prefix is cached. When a turn reports a tool error, trace
   it before judging the prompt: follow the agent service's HTTP
   error log to the called service's log by request ID, since a local
   setup fault, such as expired cloud credentials, surfaces as a
   generic 500.
   Keep a numbered list of the exact messages Bob sends and each
   turn's word count under each variant. Once the variant or
   reminder changed mid-chat, the turns no longer compare, so
   when he settles on settings, give him the list to resend in a
   fresh chat and compare each turn with its earlier versions.
   Watch drafting turns for a draft written in the chat and again
   into a document: it doubles the longest output and its time.
9. Bob builds a prompt up from a stripped base in very small
   iterations, keeping each added word minimal. Per iteration, pick
   one behavior the base never exercised, such as document
   citations or product questions, give him one test message and
   the expected pass or failure, and propose the smallest wording
   only once a test fails. Start with the bare rule, such as the tag
   format alone, and compare its word count with the default prompt's
   section; add a clause, such as where the tag goes, only after a
   test shows that failure. Confirm a pass from the stored reply
   text, such as a literal <cite tag, not from the answer reading
   well. Never upload customer documents; use the saved test library
   or files the agent created in earlier test chats. Write test messages in the language
   Bob tests in, such as Hebrew, and name each file to attach. For a
   multi-file test, tell him to attach the files as composer chips:
   without attachments the agent lists the library, whose listing
   reads the search index, so unindexed agent-created files look
   absent. For an editing test, ask for a
   change the document cannot already contain, such as a new clause,
   since earlier test chats may have made the obvious edit. Before proposing a rule, grep the tool
   definitions for it: tool descriptions still reach the model, so a
   rule they already state, such as when to create a document, needs
   no prompt words, but still check the output format: a tool can be
   called correctly while its result comes back in its provider's
   style, such as research links wrapped in parentheses and titled by
   domain rather than source name. Check each link's title, wrapping
   and position, and that its URL came from the tool. Fix a tool's
   format at its source rather than with prompt words, which every
   turn pays for: log the tool's raw provider output temporarily,
   find where the code renders it, fix that with a test, and remove
   the log. Grep every caller of the function you change, since a
   shared renderer can also rewrite replayed history, and replace only
   a span that is exactly the provider's markup, not one that merely
   contains it: a span covering the claim too would delete claim text.
   Such a fix and the tool description serve every prompt variant, so
   keep them in their own commit, but on the same branch.
   A rule only that tool's turns need, such as copying its
   titled links, belongs in its description or result: the model sees
   it only when the tool is offered, so other turns pay nothing. When
   a tool error sends the model off course, make the error result
   name the tools that work instead, such as the document readers
   when the search index has no content. After an
   iteration passes, commit the experiment state as a local
   checkpoint, without pushing, before starting the next one.
   Prioritize behaviors whose break is silent or
   user-visible, such as citation tags the client renders as chips.
   A convention only the client knows, such as a fenced block tag it
   renders as a copy card, fails for certain once dropped: restore it
   without testing, and test only dropped rules the model might
   follow from tool descriptions alone. Before proposing a rule that
   puts a rendered tag somewhere new, such as a citation inside a table
   cell, check that the client's Markdown renderer handles it there.
   Read each turn's stored parts in order, not only its text: a failed
   tool call can leak the model's next-step note, such as which tool to
   try, into the visible reply. Bob does not want narration banned:
   progress notes between tool calls show work is happening, and a
   prompt rule against next-step notes did not stop the leak anyway.
   Treat a note running into the answer as a persistence fault and fix
   it in code; keep any prompt rule to not naming tools. The live
   stream closes the text part before each tool call, but the chat
   service saves all of a turn's text deltas as one part ahead of the
   tool parts, so the run-in shows only after a reload or Regenerate.
   Read the raw rows, one per part, before diagnosing: a dump that
   joins text parts with no separator fakes the same run-in. When a tool's gate cannot trigger on
   the test account, such as a large-scope offer with only a few files,
   the model's stored reasoning stating the gate counts as the pass.
   To retest a failure that depends on a tool path, such as a leak
   after a tool error, read each run's tool calls in the service log
   and judge only runs that took that path; a regeneration may skip
   it. To force that path, make the tool fail on every call with a
   temporary, marked stub in its handler, such as an error saying it
   is not ready and to use other tools, and remove it after the test;
   do not change the tool's real error message for a test. Regenerate
   replaces the stored answer, so ask Bob to say check after each one.
   Treat a removed behavior as broken only when unintended, and note
   each deliberate break, such as dropped closing offers.
   Propose a rule only for a failure seen in a test, not a risk:
   an uncited claim is not a failure until shown wrong. Bob accepts
   mild excess, such as a short restatement of a proposed edit or
   one unasked sentence, rather than adding words for it. Check a
   doubtful legal claim against the primary source, such as the
   statute text, before calling it a failure, since recollection of
   the law can predate an amendment. Bob wants
   rules clear and simple, so prefer one standalone sentence over
   an exception carved into an existing rule, and weigh a product
   change, such as a button, against prompt words. Before adding
   context, such as the current date, check what the per-turn
   context already supplies.

Keep captured requests in the owner-only replay directory; they hold
customer documents and chats. Keep cleanup that should not change
behavior in a separate commit from edits meant to change it, so each
can be measured against its own baseline. Bob ships a series of
behavior changes, such as a new prompt, tool-format fixes, a trimmed
tool schema and a new subagent, as one PR, because each separate PR
costs its own review and eval runs: do not propose splitting a
complementary change off to ship first. Land them in order, prompt
first, hand-testing each (upload ~/Documents/bradwell-test-docs/, whose
SOURCES.md rebuilds it, to the test account's Vault after a local reset,
and read each chat's tool args from message_parts in the local Postgres
pod); once quality feels right, run the same eval
set over the steps, so each effect shows. When trimming tool definitions,
keep only what a frontier model cannot infer from a tool's name,
parameters and results: behavior it could not guess, routing between
overlapping tools, and rules from past failures. Drop implementation
detail and how-to the model would work out itself.
When Bob settles on a variant as the new default, follow
references/promoting-a-variant.md to replace the prompt and remove the
local-only switch."))
