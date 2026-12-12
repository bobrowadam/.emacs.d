# Promoting a prompt variant to the default

Use this when Bob settles on a variant from the local prompt switch as
the new default prompt.

1. Copy the variant file over the service's default prompt file.
2. If the variant had a per-turn reminder file, move its text into a
   constant beside the default prompt and append it to the newest user
   message only on turns whose base prompt is the default, through the
   same helper the variant switch used. Channel prompts, such as
   WhatsApp, and configured agents keep their own prompts and get no
   reminder.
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
   commits before pushing.
7. Tell Bob which other surfaces share the default prompt, such as the
   Word and Outlook add-ins: they get the new prompt untested, and the
   rules it dropped for them need eval cases.

## Git pitfalls

- To fold a fix into an earlier local commit, use `git commit --fixup`
  and autosquash onto `git merge-base HEAD origin/main`, not onto
  `origin/main`: once main has moved, rebasing onto it also replays the
  branch and can stop on unrelated conflicts.
