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
   If the reload fails with void `org-check-running-clock', `(require
   'org-clock)' first and retry: the reload kills the init.org buffer,
   whose buffer-local `kill-buffer-hook' calls that function."))
