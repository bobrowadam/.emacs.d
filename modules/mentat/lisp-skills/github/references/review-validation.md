For a source-only review, verify the requested revision first. Skip the
live checks, setup and probes below. Cite the code that enforces each
claim. Report checked-in deployment settings separately from runtime
behavior: a manifest does not establish what is running.

Before running tests, read (doc 'bradwell-dev). Run a review checkout's
tests through the repository's dev skill when one
exists, such as bradwell-dev:TEST with SERVICE "client" for client-only
Vitest changes, rather than hand-rolled npm ci, vitest, pytest or jest
jobs: a fresh review worktree lacks node_modules, the built @bradwell/*
packages and CI's dummy settings, and the dev skill also gives the
type-check step that follows.  Pass the checkout's absolute path as the
first argument to `bradwell-dev:test`. `uiop:getcwd` returns the kernel
process directory, which can differ from the session worktree.
On a checkout without node_modules, start one TEST job and wait for it
before starting a second: each job runs npm ci, and two at once fail
with EEXIST on workspace symlinks, leaving a broken node_modules.
Run that type-check as a kernel job too;
START-JOB takes a job name before the function, so a one-argument call
fails:

  (mentat-kernel:start-job "tsc"
    (lambda () (uiop:run-program "cd client && npx tsc --noEmit -p .; echo EXIT=$?"
                 :output :string :error-output :output :ignore-error-status t
                 :directory wt))
    :directory wt)

then (mentat-kernel:wait-job ID :timeout 580), since the lisp tool caps a
call at 600 seconds.  When a PR adds an entry to a registry, such as a
new agent tool, add the repository's catalog-wide invariant tests to the
paths, such as Bradwell research-py's webapp_agent/security_test.py,
which fails on any tool not classified as read-only or an allowed
mutation: the tool's own test file passes without it.  When a PR
changes a shared default, such as a concurrency limit, or emits a new
event, grep the test tree for the old value and the spied function and
add those test files to the paths: tests in files the PR left untouched
still assert the old behavior and fail on a CI shard.

When a PR makes a request field required or drops a server-side
default, find every caller with git grep on the endpoint path across
services, clients and eval scripts, then check rollout skew: Bradwell's
deploy-services-prod.yml rolls services out in parallel from a matrix
and the client after them, and open tabs and Office add-ins keep the old
bundle with no forced reload, so old callers get a 400 or 422 until they
upgrade.  Suggest staging it: accept and default the missing field
first, and require it in a later release.

When reviewing agent permissions, follow one turn per channel from the
stored session source through tool selection, execution and service
permissions. Record reads, saved changes and external sends separately.
A service can allow specific writes even when the credential says
`read-only`. For actions that need consent, compare the preview with the
stored action the service executes. Check whose approval the service
requires. A prompt asking for consent does not enforce that decision.

For revocation, distinguish unlinking an account from withdrawing an
organization's grant. Trace each decision through cache expiry and
invalidation before calling it immediate: a fresh link lookup can still
use a cached grant. Check when queued and scheduled work rechecks access.

For retention claims, follow one message into each copy, including retry
records, attachments, derived memories and tool traces. Match each copy
to its own deletion trigger. Clearing a worker's payload says nothing
about how long a trace provider keeps the same text.

Scope a PR review from GitHub, not a local base ref: take the file list
from `gh pr view PR --json files` and the diff from `gh pr diff PR`,
since `git diff origin/main...HEAD` in a review checkout counts commits
merged to main after the last fetch when origin/main is stale.

Check CI before writing findings. Use `gh pr checks PR` for the live
head. For a review pinned to a specific commit, use `gh run list --commit
SHA --json databaseId,headSha,name,conclusion,url` with the full reviewed
SHA instead: the PR may already point at a follow-up push. Inspect
`gh run view RUN --json jobs` for the relevant jobs and steps. Report
what ran at that SHA separately from any tests you ran locally.
A green job does not mean the PR's tests ran: grep the test job's log
for each changed test file, picking the job by its full name (such as
`TypeScript Unit Tests / services/files`, not the first job matching the
workspace, which can be its Docker build), and run gh from the checkout
or pass -R, since outside a repository it fails silently. Look for
pytest `s` marks or Jest `PASS FILE` lines and the suite skip count,
since
DB-gated suites skip silently when CI never sets their env var (such as
knowledge-py tests gated on UPLOAD_TEST_DATABASE_URL). Read the file's
skip condition, then run the skipped tests locally against a disposable
database: `docker run -d --rm --name NAME -p 127.0.0.1:PORT:5432` with
the host, port and database name the guard demands, run the worktree's
.venv/bin/python -m pytest -rs with the URL added to the
pytest-environment below, confirm nothing skipped, then stop that
container. Never point the tests at a container you did not start.
Report the CI skip as a validation gap.

For a scratch Python probe in a review checkout, run the worktree
root's .venv/bin/python, where bradwell-dev:TEST syncs, from the service
directory with (bradwell-dev::pytest-environment WORKFLOW-TEXT) plus
PYTHONPATH and PYTHONDONTWRITEBYTECODE in the child environment.  When a PR moves a server-side rule to the client,
such as a time threshold, check whose clock and data the client compares:
a client using Date.now() against a server timestamp acts early on a
skewed clock, and a check placed in a shared read path also runs on every
background poll, not just on load.  When the change calls an external
API, check its assumptions with read-only live requests, such as field
names, sort order and whether a limit truncates the results: mocked tests
only confirm what the author expected. For an offline review of model
routing, compare the effective model in token counting and streaming,
then stub provider clients and force a retryable failure before output.
Capture each attempt's effort at the adapter boundary and compare it
with the policy for that candidate: a fallback can inherit the primary's
settings or silently use the provider default. Check completion logs
against the work actually dispatched after per-call overrides.

For provider telemetry, drive the pinned SDK with `httpx.MockTransport`.
Return an HTTP 429 and, separately, an HTTP 200 stream with an SSE
`event: error` before content: a response hook sees only the status.
Simulate backoff by advancing a fake monotonic clock in the adapter's
sleep stub. Compare elapsed time to first content and logged outcomes for
same-model retries versus a real model switch. Match the events from each
provider's streaming and non-streaming paths to the alert's exact filters,
and search for direct SDK calls bypassing the instrumented adapter. Check
that the recent window spans at least the run interval: a longer baseline
cannot recover a spike that never falls in a recent window.

Before reporting a suspected regression, prove it. For a read-only
checkout, run an in-memory probe with `python -B -c` or `node -e` and
read base source via `git show BASE:PATH` without redirecting to a file.
When reviewing a pushed head over work in progress, pin `headRefOid` and
use `git grep PATTERN SHA -- PATH` and `git show SHA:PATH | nl -ba` for
callers and line links. Run Python probes with `.venv/bin/python -BI -`
and load the reviewed modules and their local dependencies from those Git
blobs, not the checkout. Register each `types.ModuleType` in `sys.modules`
with its `__package__` set before `exec(compile(source, path, 'exec'),
vars(module))` so relative imports resolve to the pinned code.
When writes are permitted, write a scratch test for the input, run it on
the PR's file, then copy the base version beside it with git show
BASE:PATH > zzold.ts, point a copy of the test at ./zzold and run that
too, so one checkout's setup shows the before and after without a
second worktree; delete the scratch files and report both results.
One test can import both, as `* as neu` and `* as old from "./zzold"`,
and log each case's outcome; the client's Vitest hides console.log, so
run it with npx vitest run FILE --silent=false. When a PR routes inputs
around a fail-closed check, probe the kinds of input that check guarded,
such as markup the engine might drop: a later check may still catch them.
When a PR sends a file to a different reader than its name or MIME type
implies, such as content sniffing after an Office reader fails, check
any per-type cost settings keyed by the declared type, such as Bradwell
knowledge-py's FILE_PROCESSING_EXTRACTION_MEMORY_FACTORS in the prod
k8s overlay: admission still charges the declared type, so a costlier
reader can run under a smaller reservation.
Also check what the old code ignored that the new code now reads, such
as text inside tracked deletions: widening a reader is a common source
of regressions the author's tests never cover.  Likewise, when a PR
repairs input that used to be rejected up front, such as rebuilding a
cut-off ZIP index, probe partly recovered input, such as a package missing
a later part, through every reader it now reaches: a reader's own
exception, such as python-pptx's KeyError for a missing slide, may not be
mapped to the old 400 and becomes a 500 with retries and error logs.
Drive the endpoint by importing the PR's own test helper from a scratch
script outside the repository, with the service's tests/ on sys.path.
When a fix cleans up on
client disconnect, check that the disconnect actually reaches its
handler: NestJS's StreamableFile, like Node's pipe(), unpipes on response
close without destroying the source stream, so a test that calls
stream.destroy() directly passes while the real cancel path never fires;
prove it with a node -e pipe into a destroyed Writable.  When a fix treats a
missing value as a signal, such as showing formula text when a
spreadsheet cell has no cached result, probe inputs where the same
empty value is legitimate, such as an Excel formula that evaluated to
an empty string, which openpyxl reads as None and ExcelJS as an
undefined result: the fallback then fires on ordinary user files.  When a PR rejects
files on a value read from headers, such as audio duration, probe files
whose header only lets readers estimate it: a VBR MP3 encoded with
ffmpeg -write_xing 0 that opens with silence reads as twice its length
in tinytag and ffprobe, which extrapolate from the first frames'
bitrate, so an exact-source-only gate is the fix to suggest.  When a
PR adds a pure-Python per-character loop, such as an encoding
heuristic, time it at the upload size limit and check whether its
caller runs on the event loop rather than in asyncio.to_thread: it
stalls every request in the service.  When a PR relies on a
pinned dependency's behavior, such as a vendored editor library
round-tripping a new attribute, read its source at the pinned release
tag with git show TAG:PATH in the library's repository rather than
checking a tag out, which moves another checkout's HEAD; then prove the
behavior with a scratch .mjs outside the repository that imports the
package's dist by absolute path from the review worktree's
node_modules, after checking its package.json version: the primary
checkout's node_modules may hold an older release.  Absence of a
property on save is a common loss, as in serializers that write
VALUE || undefined and so drop an explicit false.

For a framework upgrade mixed with formatting commits, use `git log
--oneline BASE..SHA` to isolate the semantic ranges. Read `git diff -w
LAST_FORMAT SHA -- PATH` for the port and check any earlier semantic
commits separately. Compare defaults in both locked versions, not just
renamed calls. Trace absent, empty and malformed environment values from
the launch scripts through the provider to the application: dropping an
empty string before validation can turn an invalid flag into a default-on
feature. Check what middleware the new server installs implicitly against
actual probe traffic; a default access logger can log every health check.

To tell whether an unexpected CI result predates a PR, find a comparable
base-branch job. Check `gh run view RUN --json jobs` first: a successful
workflow can skip the relevant job. If it ran only on PRs, use
`gh pr list --state merged --limit 100 --json number,files` to find a
recent change to the same paths, then `gh pr checks PR` for the matching
job and environment. For Terraform plans, compare resource addresses,
actions and changed attributes, not just totals. Matching addresses alone
don't establish identical changes. Report what predates the PR separately
from what the deployment will apply: recurring changes still take effect.

For a Terraform change, read the infra-check plan log at the SHA, piped
through `sed 's/\x1b\[[0-9;]*m//g'` and grep for `Error:` and `on FILE
line`: an author's `terraform validate` evaluates no real values, so a
plan can still fail, such as `coalesce(x, "")` erroring when every
argument is null or empty, on module instances the change never meant
to touch.  When Terraform reads a file outside `infrastructure/`, such as
`filebase64sha256` of a client file for a CSP hash, check that the
deploy workflow's `infrastructure` paths filter (Bradwell's
`.github/workflows/detect-deploy-changes.yml`) lists it: otherwise a PR
changing only that file never re-applies Terraform and the two drift.

Before reporting a watch failure, compare the watched SHA with
`gh pr view N --json headRefOid,statusCheckRollup`. If the head moved,
check `gh run list --commit NEW_SHA --json name,status,conclusion,url`.
Report the current checks first and label the old result separately:
a cancelled run can fail its summary job without a test failing on the
new head.

If GitHub reports a conflict, fetch main and preview the merge in the PR
checkout with `git merge-tree --write-tree --name-only HEAD origin/main`.
Exit 1 means conflicts. Inspect `git show TREE:PATH` using the tree ID on
the first output line to see the markers without changing the checkout.

To check whether merging main into a PR changed the author's patch,
verify the merge's parents with `git show -s --format=%P M` (PR first,
main second). Compare the first field of each result:

    git diff M^2...M^1 | git patch-id --stable
    git diff M^2 M | git patch-id --stable

These isolate the PR before and after the merge. A first-parent diff
alone includes all incoming work from main. If the IDs differ, repeat
both diffs with `-U0` before concluding the edits changed. An adjacent
change on main can alter the context lines included in the patch ID.
Inspect `git show --remerge-diff M` and the overlapping hunks even when
the zero-context IDs match: they cannot confirm placement, and stable
patch IDs ignore whitespace.

Read a failed check's assertions
with gh run view --job JOB_ID --log-failed, piped through grep for FAIL
and AssertionError; gh api .../actions/jobs/ID/logs refuses colored
output unless you pass --allow-escape-sequences.  When the failing step
is a script rather than a test runner, strip ANSI codes and read the
lines before each marker with grep -B14 '##\[error\]': the cause is in
the failed command's stderr.  A Docker Hub `429 Too Many Requests` from
auth.docker.io, or `failed to resolve reference "docker.io/..."`, is a
registry rate limit, not the PR: rerun with gh run rerun RUN --failed
once the run completes, and tell Bob that the merge queue runs the same
jobs, so a lasting limit stalls queued PRs too.  When a PR changes a
function's arguments, grep the whole test tree for exact-argument
assertions on it, such as toHaveBeenCalledWith: tests in other suites
that the author didn't run fail only on a CI shard.  After rebasing a
branch onto main, rerun its new tests before pushing: main may have
changed a call's arguments, such as adding an AbortSignal, which breaks
the branch's exact-argument assertions without a conflict.  When a review
names sibling PRs, list each one's files with gh pr view N --json files,
fetch its head SHA and diff the files it shares with the reviewed PR:
siblings often fix the same bug differently, with different reason codes
or messages on the same lines, so the second merge conflicts and Bob must
choose one approach.  Compare the two fixes and recommend which parts of
each to keep.  Also check Bob's own open PRs, from gh pr list --author
@me --json number,files, for shared files, and report what the reviewed
PR duplicates of his and what each covers alone: a teammate may fix half
of a bug Bob is already fixing.  When Bob's PR has an approval whose
commit_id equals its current head and every reviewer comment is
answered, recommend merging it first and asking the teammate to rebase and
drop the duplicated part, rather than folding his change into theirs,
which discards a finished review.  When Bob's PR has no approval yet and
the teammate's covers the same fix, recommend reviewing their PR,
posting what only his covers as review comments, and closing his PR, keeping
its branch.  Don't frame this as needing the teammate's agreement:
reviewing and closing his own PR changes nothing of theirs.  Check both with gh api
.../pulls/N/reviews and .../comments before calling it ready: an
approval on an older head with unanswered threads is not ready.
