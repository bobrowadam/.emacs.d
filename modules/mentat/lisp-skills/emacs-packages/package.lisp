(defpackage #:emacs-packages
  (:use #:cl)
  (:documentation
   "Diagnose Emacs package loading and configuration in Bob's running Emacs.

1. Use the exact error to find the package and the expression that computes
   the failing path. Inspect live values and their origins with EMACS-EVAL
   (see DOC 'KERNEL): use `locate-library' for load-path resolution and
   `symbol-file' for the definition already loaded. For authentication,
   report only credential presence, never the value.
2. Compare the loaded artifact with the package's source checkout and the
   Elpaca :files recipe. Look for bundled assets in the source before calling
   them missing. A linked .el can resolve to the source via `file-truename',
   while a generated .elc resolves to the build directory; a sibling data
   path can therefore work from source and fail after compilation.
3. Prefer a package-provided directory variable or a recipe correction over
   changing generated builds. If the package initializes that variable with
   `defvar', set its default before package load in the `use-package' :init
   block in ~/.emacs.d/init.org. Change the literate source, not its tangled
   output. Apply the equivalent value in live Emacs when safe, then exercise
   the exact failing package operation and verify its result. Clear only
   the relevant cache if it would otherwise hide the effect of the fix.
   When sharing behavior with Mentat, trace both callers first. Extract
   the common operation once, with ordinary Emacs inputs. Keep prompt
   context, scoring policy and callback signatures in the adapter; verify
   the generic operation works without loading Mentat and the adapter
   delegates to it rather than reimplementing it.
4. To apply a config edit to live Emacs, don't rely on
   `(bob/compile-and-load-init-file)' alone: modules such as bob-mentat.el
   load through `use-package' as features, so an already-loaded feature is
   not reread. Evaluate the changed top-level forms with EMACS-EVAL, then
   verify the effect, such as SESSIONS:CHECK-ROLE for a new Mentat role.
   To add a role or change a session's tool set, read
   references/mentat-roles.md first.
   If the reload fails with void `org-check-running-clock', `(require
   'org-clock)' first and retry: the reload kills the init.org buffer,
   whose buffer-local `kill-buffer-hook' calls that function.
   For emacsclient, read `server-name' with EMACS-EVAL and pass it
   with -s to target the same running editor.

Key bindings across modes

1. Bind the parent map first, then probe each requested mode with
   `(with-temp-buffer (delay-mode-hooks (funcall mode)) (key-binding key))'.
   Check the effective binding, not just `derived-mode-p': a child can
   shadow the key or omit the parent map. Bind only the exceptions,
   using `with-eval-after-load' for maps defined by deferred packages.
2. Apply individual changes with `keymap-set' on the existing live map;
   reloading `defvar-keymap' leaves it unchanged. If replacing a whole
   map, re-evaluate its expansion with `setq' and use `use-local-map' in
   buffers still holding the old map. Repeat the probes after reload.
3. For completion commands, temporarily bind `completion-in-region-function'
   to a callback that runs `completion-all-completions' on the supplied
   region text, table, predicate and point offset. Check actual candidates
   without opening a popup. Verify later init settings don't replace
   `completion-category-overrides' and discard package-specific styles.

Isolated tests that write package state

Start a separate Emacs with `-Q --init-directory TEMP', set any relevant
package storage paths and server socket directory inside TEMP before
requiring the package, and verify the resolved paths before the first
fixture write. For Mentat, explicitly set `mentat-registry-file' to a
fixture path before `(require 'mentat)'; its default is computed at load
time, so changing `user-emacs-directory' afterward does not redirect it.

Command fails only from some buffers

`process-file: Setting current directory: No such file or directory' means
the current buffer's `default-directory' no longer exists, often a removed
worktree inherited by a long-lived buffer such as *Mentat Inbox*. Passing
`git -C ROOT' does not help: `process-file' still uses the caller's
directory as its working directory. List buffers whose `default-directory'
fails `file-directory-p', reproduce by calling the suspected helper inside
`with-current-buffer' on one of them, and fix the helper by binding
`default-directory' to the target root. As an immediate workaround, set
the stale buffer's `default-directory' to an existing directory.
Read the error in *Messages*, not *Backtrace*: a backtrace ending in
`minibuffer-quit' only records Bob's C-g under `debug-on-quit'.

State missing after restart

1. Read values in the affected buffer with `with-current-buffer' without
   selecting it. Trace the creation and save paths before blaming startup:
   active buffer-local state, named presets, and minibuffer history can use
   separate stores. A buffer-local value needs an explicit save/restore path.
2. For savehist, check the live `savehist-file' and inspect only the data
   assignments for the relevant variables. Being listed in
   `savehist-additional-variables' or `savehist-minibuffer-history-variables'
   does not mean a nonempty value was written. If history contains a query,
   it can recover that text, not settings stored separately.
3. Savehist saves whatever value is current when it runs, so a `let'
   binding active during a save, or a session whose load lost a race,
   writes nil over saved state. Keep valuable state such as named
   presets in a dedicated file written atomically on each change. After
   moving a variable off savehist, also `delq' it from the live
   `savehist-additional-variables', or the old copy keeps being saved and
   loads over the new store at startup."))
