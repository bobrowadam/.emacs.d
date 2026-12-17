# Apply config edits to live Emacs

- bob/compile-and-load-init-file doesn't reread already-loaded features such as
bob-mentat.el. Evaluate changed top-level forms with EMACS-EVAL and verify, e.g.
SESSIONS:CHECK-ROLE. Read mentat-roles before adding roles or changing tool sets.
- If reload fails with void org-check-running-clock, (require 'org-clock) and retry.
- For emacsclient, read server-name and pass it with -s.
- When sharing behavior with Mentat, trace both callers, extract one generic operation with
ordinary Emacs inputs, keep prompts, scoring and callbacks in the adapter, and verify it
works without Mentat.
