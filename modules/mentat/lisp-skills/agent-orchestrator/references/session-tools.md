# Explain tool differences across projects

Check .mentat/exclude-tools in the worktree then main checkout. Mentat passes exclusions to
Pi via --exclude-tools. Verify local scope with git check-ignore -v. Then check :tools and
:disabled-tools in mentat-pi-profiles and the live tools view. Per-session selections persist
across reload.

Explain before changing. Edit only on request. Keep personal choices local in shared repos.
Exclude bash for backgroundable kernel commands; exclude edit only for Lisp projects using
lisp-forms. Project exclusions apply to new or restarted sessions.
