# Promoting a prompt variant to the default

Use this when Bob settles on a variant from the local prompt switch as
the new default prompt.

1. Copy the variant file over the service's default prompt file.
2. If the variant had a per-turn reminder file, move its text into a
   constant beside the default prompt and append it to the newest user
   message only on turns whose base prompt is the default, through the
   same helper the variant switch used. Channel prompts, such as
   WhatsApp, and configured agents keep their own prompts and get no
   reminder. Append it after `inject_working_context`, beside
   `add_reply_instruction` in the agent loop, not in the controller
   before the loop: the cache breakpoint goes on the message's last
   block, so unsaved text placed before it makes the next turn miss
   the cache written for that message.
3. Remove the switch. Check out the branch's merge base for every
   client and gateway path the switch touched, then `git rm` the files
   it added: checkout restores modified files but leaves added ones in
   place. Grep the tree for the variant field name and any local-only
   capture markers afterwards; both must be gone.
4. Delete tests that assert the old prompt's wording, since the repo
   forbids prompt-wording tests; keep negative guards, such as "must not
   name these tools", that still pass. Update eval scripts that match
   prompt excerpts, such as a prompt-leak judge's telltales, with
   distinctive phrases from the new prompt.
5. Run ruff on the changed files and the service's full test suite:
   every importer of the default prompt can break.
6. Commit locally. The history still holds the experiment checkpoint
   with the switch and capture hooks, so squash the branch into clean
   commits before pushing: save a backup branch, rebuild the commits
   on the merge base, check the tree matches the backup, and grep the
   diff for local-only markers and absolute paths. Then rebase onto
   `origin/main`. When the default prompt file conflicts, keep the new
   prompt, and list the rules main added to the old one since the
   branch was cut (`git log MERGE-BASE..origin/main -- PROMPT-FILE`):
   they are teammates' recent fixes the new prompt silently undoes.
   Rerun the full suite after the rebase.
7. Tell Bob which other surfaces share the default prompt, such as the
   Word and Outlook add-ins: they get the new prompt untested, and the
   rules it dropped for them need eval cases.
8. Write the eval cases for the dropped rules as an Org note in
   grove, not in the repo. Inventory every behavior the old prompt on
   `origin/main` covered that the new one drops, and group the cases
   by where each rule should live if a test fails: a planned
   subagent, such as editing, a tool's description, the prompt, or the
   per-turn reminder. Give each case a message to send and what
   passing looks like, tag the rules teammates added recently with
   their ticket so they run first, and note deliberate breaks.
   Run honesty rules before style rules: not claiming to have reviewed
   material it didn't read, naming the document an answer used,
   keeping uncertain conclusions hedged, and retrieving an external
   authority before naming it. Length evals don't measure them, and a
   push for short answers makes confident overclaiming likelier. Grep
   the tool definitions for each dropped rule before assuming a tool
   carries it, and for instructions that contradict it: some prompt
   rules override a tool description, such as "no heading styles"
   against a tool that says to use Heading1, and dropping them
   brings back the bug they fixed. When the real fix lies elsewhere,
   such as a template's heading color, merge it with or before the
   prompt change: shipping the prompt first puts the old bug back in
   production until the follow-up lands. List for Bob, before merge, the
   dropped rules no tool already carries, since an eval only finds
   their loss after it ships: what to say about work another service does after the
   reply, such as background memory saving; routing a request type
   to a tool, such as "suggest changes" to document proposals; when
   a tool is required, such as research for legal figures; and
   escaping in markup the client parses, such as quotes in citation
   attributes. Run
   `git log -S "PHRASE" -- PROMPT-FILE` on each distinctive rule to
   find the fix that added it and whether it lived only in the prompt.
9. When dispatching a reviewer for the trimmed prompt, put the
   eval-case note's path, the cases already passed and the trimming
   rule (add a short sentence only where a case fails) in its
   handoff. Triage review findings against the eval
   evidence before fixing anything, since a reviewer without it reads
   each dropped rule as a regression. Match the finding to the exact
   behavior the test exercised; a pass on a different step doesn't
   resolve it. Preserve explicit trust boundaries where untrusted data
   enters the prompt, such as the memory catalog: one safe answer doesn't
   make the boundary redundant. Otherwise fix concrete defects before
   merge: code placement, such as the reminder and the cache
   breakpoint, a tool description that now gives a wrong instruction,
   and a reminder wording that overrides a prompt exception. Record the
   rest in the eval-case note as cases to validate during the
   tool-spec work, each with its case, its likely home and the rule to
   add a short sentence only if the case fails; never restore the old
   prompt's wording. After the fixes, smoke-test each fix and the
   highest-risk open findings with one short local chat apiece, read
   from the stored parts, before full evals.

10. After production deploys, check real answers. Confirm the turns
    ran the new prompt: the service's pods report `service.version`
    in Elasticsearch, and `git ls-remote --tags origin VERSION` must
    point at the merge commit. Read turns with
    `(langfuse:list-named-traces :prod "webapp_agent_send_message"
    FROM TO :limit 100 :include-content t)`; each trace has
    `version`, `input` and `output`. Outputs are cut at 4,000
    characters, so count capped answers as lower bounds. Compare
    word count, headings and capped share with the same measures
    before the deploy, and separate single-question turns from large
    tasks, where length is expected. A few hours of traffic mostly
    reflects which requests arrived; propose a week on each side
    before judging. Describe customer requests only in general terms.

## Git pitfalls

- To fold a fix into an earlier local commit, use `git commit --fixup`
  and autosquash onto `git merge-base HEAD origin/main`, not onto
  `origin/main`: once main has moved, rebasing onto it also replays the
  branch and can stop on unrelated conflicts.
