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
   Reloading a file or feature leaves `defvar' and `defvar-keymap' values
   unchanged, so new key bindings stay undefined. Re-evaluate the keymap
   form with `setq' on its expansion's value, then `use-local-map' it in
   open buffers of that mode, and check `key-binding' in a temp buffer.

Isolated tests that write package state

Start a separate Emacs with `-Q --init-directory TEMP', set any relevant
package storage paths and server socket directory inside TEMP before
requiring the package, and verify the resolved paths before the first
fixture write. For Mentat, explicitly set `mentat-registry-file' to a
fixture path before `(require 'mentat)'; its default is computed at load
time, so changing `user-emacs-directory' afterward does not redirect it.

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
