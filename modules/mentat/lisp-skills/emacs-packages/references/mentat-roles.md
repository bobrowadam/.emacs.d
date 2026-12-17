# Mentat roles and session tool sets

## Adding a role

1. Write the role prompt as `~/.emacs.d/modules/mentat/roles/NAME-role.md`
   (Bradwell roles in `roles/bradwell/`), with its guide beside it.
2. Register it in `bob-mentat.el` beside the other roles:
   `(mentat-define-extension NAME :prompt-file (expand-file-name
   "modules/mentat/roles/NAME-role.md" user-emacs-directory))`. The path must be
   absolute.
3. Evaluate that form in live Emacs (see step 4 of the package docs), then
   verify with `(sessions:check-role "NAME")`.
4. Show Bob the draft role text in a fenced block before writing it.

## What a role can and cannot change

- A role only appends its prompt file. It does not change tools, model, or
  profile, so "this role needs different tools" is a profile or project
  question, not a role question.
- Tools come from the profile's `:tools` and `:disabled-tools` in
  `mentat-pi-profiles`, plus a project's `.mentat/exclude-tools` (one tool
  per line, `#` comments). Linked worktrees read the primary worktree's
  file.
- Excluding tools is not a capability boundary while `lisp` stays enabled:
  the kernel can run commands, edit files and reach the web. Exclusion only
  saves tool-description tokens and nudges behavior.

## Non-coding roles

What makes a session behave like a coding agent is its context: Pi's base
prompt and the starting directory's `AGENTS.md`. Starting a session in a
repository invites exploration of that repository even for vague,
non-coding prompts. For a general chat or research role, start sessions in
a neutral directory with no project instructions, and keep `lisp` so the
role can use `(doc 'web)` and `(doc 'writing)`.
