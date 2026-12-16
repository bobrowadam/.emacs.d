# Where a session's tools come from

Use this when Bob asks why sessions in one project have a tool, such as
native `bash` or `edit`, that sessions elsewhere lack, or wants to change it.
Check the layers in this order. The project layer is usually the answer, so
check it before tracing extension code.

1. **Project exclusions:** read `.mentat/exclude-tools` at the worktree root,
   one tool name per line. When a worktree has no copy, Mentat reads the file
   from the main checkout. Mentat passes the list to Pi as `--exclude-tools`
   (`mentat--session-project-exclusions` in `mentat-session.el`). It removes
   tools without changing the profile. Git usually ignores the file, through the
   repository or `~/.gitignore_global`, so `git check-ignore -v` shows whether a
   change stays local. In a shared repository such as bradwell-monorepo, that
   local file is the right place for Bob's personal tool choices.
2. **Profile:** the `:tools` allowlist and `:disabled-tools` of the matching
   entry in `mentat-pi-profiles`, in
   `~/.emacs.d/modules/mentat/bob-mentat.el`. The Work and Private profiles
   share the same tool list, so the profile rarely explains a difference
   between projects.
3. **Per-session changes:** the tools view (`mentat-tools.el`) can change the
   active set of a live session, and that set survives a reload.

When Bob asks to compare or explain a difference, report the cause and
propose the change; do not create or edit `.mentat/exclude-tools` until he
asks, since he may first want the kernel's fit for that project's shell work
audited.

To route shell work through the Lisp kernel, where Bob can background it, add
`bash` to the project's `.mentat/exclude-tools`. Add `edit` only for Lisp or
Elisp projects, which use `lisp-forms` for edits. The exclusion applies to new
and restarted sessions only, so tell Bob that sessions already open keep the
tool until he restarts them.
