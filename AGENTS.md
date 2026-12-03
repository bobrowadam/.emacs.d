# Emacs Configuration Repository

## File Layout
- `init.org` — main config (literate programming, ~2,900 lines).
- `early-init.el` — bootstrap, GC, Elpaca setup.
- `init-generated.el` — auto-generated from init.org; never edit it directly.
- `modules/` — custom elisp modules, loaded via `use-package` with `:ensure nil`.

## Conventions
- Package management via Elpaca (not package.el).
- Custom functions prefixed with `bob/`.
- Tangle `init.org` instead of editing `init-generated.el` directly.
- Reload: `emacsclient --eval "(bob/compile-and-load-init-file)"` after editing.

## Lisp editing and checks
- Before editing Lisp, read `(doc 'lisp-forms)` in the Mentat Lisp kernel. Use `lisp-forms` for whole top-level forms and the `edit` tool for small changes within a form or an `init.org` source block. If native `edit` is unavailable, read `(doc 'files:edit)` and use `files:edit` for exact-text replacements. Do not use shell scripts to edit Lisp files.
- Run `.mentat/checks` with `MENTAT_CHANGED_FILES` set to the changed paths (one per line). The Lisp check uses Bmacs in batch mode with installed Elpaca builds, tangles a temporary copy of `init.org`, and does not reload the live config. Run the Lisp check directly with `"${EMACS:-$HOME/Applications/Bmacs.app/Contents/MacOS/Emacs}" --batch -Q -l scripts/check-elisp.el -f bob/check-changed-elisp` if the local checks file is absent.

## Module boundaries
- Keep reusable private Emacs behavior in standalone modules under `/Users/bob/.emacs.d/modules/`. Keep Mentat-specific adapters in `/Users/bob/.emacs.d/modules/mentat/mentat-tools/`; private modules must not depend on Mentat.

## Authenticated kernel commands
- Prefer a project-specific integration. Otherwise use `(doc 'kernel)`, look up credentials with `auth-secret` using selectors such as host and user, and pass `secret-value` only in `run-command`'s per-child `:environment` or directly to the library that sends it. Never put secrets in arguments or print them.
- Do not treat child output as safe: it can include credentials the kernel does not know to redact. Do not stream authenticated output without inspecting and sanitizing it first. Use a kernel job with bounded output for long commands.
- Get approval before commands that write local state or change an external service unless Bob already authorized the exact action. After failure or cancellation, inspect state before retrying; the command may have had partial effects.

## Commits
- Always commit your changes in this repository without waiting for user review. Leave unrelated changes uncommitted.
- Use command-line Git by default. Use Magit only when explicitly requested.
