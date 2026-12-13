(defpackage #:pi-update
  (:use #:cl)
  (:import-from #:mentat-kernel #:run-command #:session-directory)
  (:import-from #:mentat-http #:jget #:obj #:parse-json #:to-json)
  (:export #:smoke)
  (:documentation
   "Update the installed Pi CLI and align Mentat's Pi dependencies as one task.
Preserve credentials, session history, memory, and unrelated edits. Reading
this skill does not authorize changes. A review-only request is read-only.

Establish the baseline first: the Mentat checkout and exact Pi executable
live Emacs uses, each process's profile and settings, the relevant Emacs
configuration, and Git status, package versions and active sessions.
Follow the checklist in references/baseline.md in this skill's directory,
~/.emacs.d/modules/mentat/lisp-skills/pi-update/. For a missing update
notice, use its read-only diagnostic before considering an update.
When one profile's npm extension or provider is missing at startup, follow
references/extension-packages.md to locate and repair its install.

Read the official Pi changelog across all intervening releases:
https://github.com/earendil-works/pi/blob/main/packages/coding-agent/CHANGELOG.md
Read the installed Pi docs and declarations for the affected APIs. Check Node,
CLI, RPC, models, authentication, extension lifecycle, and persisted formats.
Audit selected private and bundled extensions. Separate pre-existing failures
from changes caused by the release.

Update the Pi dependency pins in each affected Mentat extension workspace.
Regenerate lockfiles and install with the existing package manager. Limit
release-age exceptions to the target Pi release. Verify dependency diffs and
patch Mentat Lisp or private configuration only as compatibility requires.
Use credential-aware helpers for authenticated operations.

Verify the exact selected Pi executable and installed dependencies. If the
update notice persists, compare the notice's installed version with the
selected executable and the process command in that conversation. Classify
Emacs endpoint or transport failures separately from API compatibility.
Do not restart Emacs or retry a state-changing evaluation without evidence.

Run (doc 'mentat-checks) in the Lisp kernel for the validation workflow.
Distinguish compilation, registration, fresh no-model startup, and exercised
provider workflows. Isolate disposable smoke tests from live profiles and
sessions. Load only required sources.

After installing the aligned workspace dependencies and before changing live
Pi, smoke-test the target release in isolation:

  (pi-update:smoke \"1.8.0\")   ; :checkout DIR, :model ID, :keep T

It installs that Pi under /tmp with its own profile, routes Anthropic to a
local mock, and runs Mentat's subscription-usage extension through a 429
retry, resume, directory move, side fork, and the real SideSession. It makes
no provider calls. Confirm the result's :EXTENSION-PI matches the target;
otherwise it exercised the new CLI with stale workspace dependencies. A
failed run keeps its /tmp root for inspection. Startup and get_state only
verify registration; they do not exercise provider prompt handling. Include
a turn through the default provider when authorized, or report it untested.

Update the CLI with its existing installation method unless Bob authorizes a
migration. Confirm the semantics of pi update before running it. Do not
update extension packages, Node, Effect, TypeScript, or the compiler without
separate authorization. If a local or instrumented Pi is selected, establish
why before changing it. Do not patch Pi core or discard instrumentation.
For a managed-install migration, inspect the installer's noninteractive
behavior and check live RPC process commands before choosing the sequence:
the npm migration can uninstall the old runtime even while Pi is running.
Preserve in-use runtimes unless Bob explicitly approves that tradeoff. Verify
the new launcher resolves on live Emacs's PATH and its startup PATH; a shell
check alone does not prove either. Changing the fnm default does not update
live Emacs or its global packages. Preserve installed tools and Corepack.

Use synthetic data to test persistence, compaction, reopening, observation,
reflection, and recall. Obtain approval for provider calls and session
operations outside the update request.

Verify approved configuration changes in live Emacs. Use
bob/compile-and-load-init-file when reloading Emacs initialization. Existing
Pi processes keep loaded code and extension state. Reload only explicitly
authorized idle sessions. Read (doc 'sessions) for the reload contract.
Commit or push only with approval. Check the staged scope after requested
reviews finish.

Report normal CLI version, exact executable and version selected by live
Emacs, declared and installed dependency versions, changes, checks, and
activation state. List reloaded sessions separately from those still using
the old runtime. Report any diagnostic runtime retained by design."))
