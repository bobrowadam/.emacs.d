(defpackage #:emacs-packages
  (:use #:cl)
  (:documentation
   "Diagnose package loading and configuration in Bob's running Emacs.

1. Find the failing package and expression from the exact error. Inspect live values with
EMACS-EVAL: locate-library, symbol-file. For credentials report presence only.
2. Compare the loaded artifact with the source checkout and Elpaca :files recipe. A linked
.el resolves to source, a generated .elc to the build directory, so sibling data paths can
break after compilation.
3. Prefer a package directory variable or recipe fix over editing builds. Set defvar
defaults in the use-package :init block in ~/.emacs.d/init.org, never its tangled output.
Apply live when safe, rerun the failing operation and clear only the relevant cache.

Read live-config before applying config edits or adding Mentat roles, keybindings for mode
maps and completion, isolated-tests before writing package state, stale-directory when
commands fail only from some buffers, and lost-state when state is missing after restart."))
