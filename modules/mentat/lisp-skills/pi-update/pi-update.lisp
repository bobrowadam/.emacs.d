(defpackage #:pi-update
  (:use #:cl)
  (:import-from #:mentat-kernel #:run-command #:session-directory)
  (:import-from #:mentat-http #:jget #:obj #:parse-json #:to-json)
  (:export #:smoke)
  (:documentation
   "Update the installed Pi CLI and align Mentat's Pi dependencies as one task.
Preserve credentials, session history, memory, and unrelated edits. Reading
this skill does not authorize changes. A review-only request is read-only.

Establish the baseline:
- Identify the Mentat checkout supplying live Emacs and each affected child
  session. Use symbol-file and inspect explicit extension source paths. If
  the repository is not in the current project, check ~/source/mentat.
- Read the live default and buffer-local values of mentat-pi-program and
  compare saved configuration. Resolve node, pi, and corepack in the Emacs
  process environment. Run the exact selected Pi executable with --version.
  Identify the executables already running, separately. Do not dump process
  environments. Check fnm installations and the default Node version.
- Identify each process's PI_CODING_AGENT_DIR and profile. Inspect Pi settings,
  model configuration, and project overrides. Check auth keys and presence
  without returning credential values. Resolve symlinks before editing any
  shared configuration. Preserve permissions and links.
- Inspect bob-mentat.el, init.org, mentat-session.el, mentat-profile.el,
  mentat-rpc.el, and mentat-extensions.el as relevant. Explicit Mentat
  options can override Pi settings. Distinguish configured packages, selected
  extensions, and sources actually loaded. Confirm resolved paths.
- Record Git status, declared and installed package versions, and active
  sessions. Inspect selected private extensions for drift. Report required
  changes outside Mentat before extending the task to those repositories.

Read the official Pi changelog across all intervening releases:
https://github.com/earendil-works/pi/blob/main/packages/coding-agent/CHANGELOG.md
Read the installed Pi docs and declarations for the affected APIs. Check Node,
CLI, RPC, models, authentication, extension lifecycle, and persisted formats.
Audit selected private and bundled extensions. Separate pre-existing failures
from changes caused by the release.

Update the CLI with its existing installation method. Confirm the semantics
of pi update before running it. Do not update extension packages, Node,
Effect, TypeScript, or the compiler without separate authorization. If a
local or instrumented Pi is selected, establish why before changing it. Do
not patch Pi core, discard instrumentation, or delete an in-use runtime.
Changing the fnm default does not update live Emacs or its global packages.
Preserve installed tools and the Corepack shim.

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

Before changing live Pi, smoke-test the target release in isolation:

  (pi-update:smoke \"1.8.0\")   ; :checkout DIR, :model ID, :keep T

It installs that Pi under /tmp with its own profile, routes Anthropic to a
local mock, and runs Mentat's subscription-usage extension through a 429
retry, resume, directory move, side fork, and the real SideSession. It makes
no provider calls. Install the checkout's pi-extensions first. A failed run
keeps its /tmp root for inspection.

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
