(defpackage #:pi-update
  (:use #:cl)
  (:import-from #:mentat-kernel #:run-command #:session-directory)
  (:import-from #:mentat-http #:jget #:obj #:parse-json #:to-json)
  (:export #:smoke)
  (:documentation
   "Update the installed CLI and Mentat pins together. Review requests are read-only. Preserve
credentials, history, memory, instrumentation and unrelated edits. Never patch Pi core.
Require separate approval for migration, extension upgrades, Node, Effect, TypeScript,
compiler, provider calls, commit or push.

Read references/baseline.md first and references/validation.md before changing
dependencies. Align pins, regenerate lockfiles and install with existing tooling. Limit age
exceptions to the target release. Smoke-test before switching live Pi. Verify pi update
semantics and why any custom runtime was selected.

Keep the installation method. For approved migrations inspect unattended behavior: npm
migration may uninstall running runtimes. Preserve them unless explicitly authorized. Check
live and startup Emacs PATH, global tools and Corepack. Changing fnm defaults doesn't
update live Emacs.

Reload only explicitly authorized idle sessions per (doc 'sessions). See
references/notices.md for missing notices or references/extension-packages.md for missing
providers."))
