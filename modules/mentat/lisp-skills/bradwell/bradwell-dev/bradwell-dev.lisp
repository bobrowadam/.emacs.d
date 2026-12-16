(defpackage #:bradwell-dev
  (:use #:cl)
  (:import-from #:mentat-kernel #:run-command #:start-job)
  (:import-from #:mentat-http #:obj)
  (:export #:status #:start #:output #:test)
  (:documentation
   "Inspect or explicitly start the local Bradwell environment, and run a
service's tests the way CI does.

  (bradwell-dev:status)
  (bradwell-dev:output :lines 200 :pattern \"error|warn\")
  (bradwell-dev:start worktree)
  (bradwell-dev:test worktree \"services/research-py\"
                     :paths '(\"tests/test_tabular_review.py\"))

TEST starts a background job and returns its ID; the result arrives later.
Python services run uv sync --all-extras and pytest -m \"not retrieval\" with
the dummy env of the Run pytest step in .github/workflows/ci-checks.yml, read
at call time and passed only to the child. They sync into the worktree's own
.venv through UV_PROJECT_ENVIRONMENT; a .venv symlink to another checkout is
replaced, leaving its target alone. TypeScript services run npm ci when
the worktree has no node_modules, first downloading any gitignored
docx-editor tarball the manifests name but vendor/ lacks, then build
public-errors, docx-proposals and services-common and run npm test for
the workspace. TEST never touches the local cluster.

Use TEST for any worktree, a PR review checkout included, and SERVICE
\"client\" for client Vitest files, rather than hand-running npm ci, builds,
vitest, jest or pytest: a fresh worktree lacks node_modules and the built
@bradwell/* packages, and research-py's pytest fails collection on settings
validation without CI's dummy env; TEST supplies both. TEST runs only the
service's own runner, so node:test files outside its pattern, such as
services/files/scripts/**/*.test.ts, report no tests found: after TEST has
set the worktree up, run those with npx tsx --test FILE from the service.
TEST does not type-check either: after it, run npx tsc --noEmit -p . from
each changed workspace and judge it by the exit status, not piped through
tail, which reports tail's status. If it fails on packages TEST does not
build, such as the client's @bradwell/sub-processors, judge only errors in
the changed files and compare the error count with the unchanged tree: a
whole-workspace tsc then fails with or without the change, so leave it out
of any .mentat/checks file. A shell job runs
/bin/sh, so leave out bash-only syntax such as ${PIPESTATUS[0]}: it fails
the line and reports a nonzero status without type-checking anything.
To check a suspected bug in a shared package, such as a reviewer's
hypothesis about @bradwell/docx-proposals, after TEST has built it run a
scratch .mjs placed inside a service that depends on it, such as
services/files, with node: only there does node resolve @bradwell/*
from the worktree's node_modules. Delete the scratch file afterwards.

While working, pass PATHS for the files you changed; run the whole suite
only before opening a PR. List the existing test files first, such as with
ls or grep -l for the changed symbol, rather than guessing a FOO_test.py
name: one missing path makes pytest collect nothing, yet the job still
completes, so read its output for the pass count. A rebase leaves the built services-common stale,
so dependents fail on missing exports until TEST rebuilds it. CI runs only
ruff check, never ruff format: many research-py files are unformatted, so
never run ruff format on whole files. Check changed files as CI does, with
the version pinned in ci-checks.yml and F401 ignored, such as uvx
ruff@0.15.10 check FILES --extend-ignore F401: the default config reports
dozens of errors CI never sees. Use the same command in any check Bob
keeps, such as a .mentat/checks line, so it does not fail on findings CI
ignores. When a full suite run shows failures outside the change, compare
the failing test IDs with a run on the unchanged tree before reporting
them as pre-existing: knowledge-py, like research-py, has tests that fail
without the local environment. Format TypeScript and JSON with the
repository's Biome (node_modules/.bin/biome format --write FILE), not
Prettier: Biome is the checked formatter and its output differs.
research-py's PostgreSQL integration tests skip silently unless
KNOWLEDGE_TEST_DATABASE_URL is set; for changes to SQL, set it to the local
database as a plain postgresql:// URL and check the tests ran, not skipped.
They live in services/research-py/tests/, outside research_py/, so before
pushing a removed or renamed function, grep both trees for its callers:
a run over research_py/ alone misses them, and CI then fails.
The files service's *.integration.spec.ts files likewise skip unless
UPLOAD_TEST_DATABASE_URL names the isolated upload_tests database on
localhost:55439, as services/files/UPLOADS.md shows; the specs refuse any
other database. Set it for changes to upload or processing SQL. The
chats service's *.integration.spec.ts files skip unless
DILIGENCE_TEST_DATABASE_URL is set; for changes to chat or share SQL,
point it at the local database and run them with npx jest PATTERN from
services/chats.

For an offline media-ingestion regression, generate a tiny synthetic fixture
with the offending container layout and mock cloud clients at the upload and
recognition boundary. Check the bytes the uploader receives, not merely that
it was called. For a lossless audio container change, check the box order
and compare the source and staged packet hashes and timestamps with
ffmpeg -v error -i FILE -map 0:a:0 -c:a copy -f framehash -. Gate only
fixture tests on the optional generator; keep rejection and cancellation
checks runnable without it. Use an event to hold an upload thread open,
cancel the request, and check that cleanup waits for the upload before
removing its input and the staged object.

Check status first. Running pods and a 200 from the client do not
mean sign-in works: before reporting the stack ready, grep recent
users-service logs for ExpiredTokenException. If it appears, run
task dev-refresh-aws; it restarts research-service too, so first check
that no session is mid-run against it. The Skaffold pane's directory is the deployed worktree.
Only start on Bob's explicit request for that checkout: task dev replaces
local services and deletes the local Bradwell namespace. Never run dev-cleanup
through this workflow. The detached job keeps running if you stop waiting.
Use STATUS for its exit status and the private log for setup output. If it
shows an AWS SSO login or another prompt, tell Bob instead of retrying.
Summarize logs without exposing user data or tokens.

Skaffold redeploys a service whenever a file under it changes in the
deployed worktree, test files included, and the restart drops in-flight
requests. Finish every edit before starting an eval or other run against
the local stack, and wait for kubectl -n bradwell rollout status on the
service first. Run local scripts that import the deployed service's code
with PYTHONDONTWRITEBYTECODE=1: their __pycache__ writes count as changes
and restart the service mid-run. If requests then fail with ConnectError or
RemoteProtocolError, wait for the rollout and rerun only the failed ones.

Before proposing a new paid chat-eval run to compare two designs, check
whether earlier runs' saved data answers it: replay the stored tool inputs,
such as the agent's search queries in message_parts, through each variant
and compare results, with no model calls. Run the replay script from
services/research-py with PYTHONPATH=.:../common-py and the environment of
(bradwell-dev::pytest-environment WORKFLOW-TEXT) exported to the child:
importing research_py fails settings validation without it. For a ranking
change, capture each query's raw ranked lists once and score several
weights offline, check that the probe the change targets actually
improves, and list that probe's matches with their timestamps to see why:
an intuitive signal such as recency can lose more queries than it wins.
For a retrieval change that adds a model, such as a relevance scorer, Bob
wants retrieval tested alone first: score the stored candidates for each
probe's question and report where the source and its known corrections
rank and whether they pass the thresholds, before any agent run.
Score with Bradwell's own provider, never Jev, TypeSafe or Bob's personal
Azure key: those are private. Bradwell calls OpenAI's /v1/decisions with
gpt-6-luna directly, not through Bedrock, at the OPENAI_BASE_URL in the
k8s overlay; read the key into the child's environment with kubectl -n
bradwell exec deploy/research-service -- printenv OPENAI_API_KEY, never
printing it. With the results, give the scorer's marginal cost per search
call over the design it replaces, such as free keyword search, scaled to
the chat sizes in question. Leave out the main model's cost of reading what
retrieval returns, which is the same for both designs at one budget.
Bob checks the scorer's latency next, before any paid run, so measure it
in the same script. references/model-scored-retrieval.md gives the
scorer setup that ranked best and how to measure it.
Propose a paid run only to confirm what the replay shows. Size each
proposal to the decision it informs and state its cost: Bob declines runs
costing several hundred dollars for a secondary question, so lead with a
cheaper design, such as fewer variants, reps or probes, or reused captured
data. Before proposing an existing eval suite, such as harvey_labs, for a
change, check that its cases reach the changed code: a suite of one-message
chats never exercises multi-turn behavior such as compaction, so chain its
tasks in one chat or say it cannot measure the change.
For a change to how the agent answers, such as length or formatting,
read references/answer-quality-evals.md first: Bob wants research, a
definition of a good answer and a fast quality eval before any prompt edit.
For a change to what the agent reads, such as a reminder or where and how
retrieved text sits, Bob wants a single-call test before any eval run,
without the orchestrated harness: rebuild the context at the decision
point from the stored session, meaning the system prompt with the
compacted record, the probe's question with its working-context block,
and the agent's recorded search call with the results its query returns
on replay. Vary only the element under test, make one model call per
variant about three times, and compare each answer with the control, or
check whether the agent's next tool call opens the turns holding the
missing fact. references/single-call-context-tests.md gives how to
capture the exact request and replay it. When eval runs are too noisy to
judge a fix, Bob approves a replay benchmark in that harness that runs
the feature-off ceiling, today's design and the candidate fixes on every
probe about three times; the same reference gives its procedure.

Before a PR cites eval quality, run the full probe set once on the final
design: a small sample can hide a regression, especially from a change
that removes context such as verbatim turns. To fix a regression, Bob
prefers iterating on one failing probe at a time, holding agreed
constraints such as the record budget fixed, over another full run. First
query the session's messages to find where the correct fact lives relative
to the message the agent found, such as a correction in the next turn that
shares no words with the question. Classify every failing probe this way
before building a fix, and pick a probe whose cause is the most common: Bob
rejects a fix for a pattern only one probe shows. Classify by evidence, not
by the grader's reasons: replay each probe's recorded queries through the
search, find the turns holding the missing fact, and check whether search
returned them. A grader's \"missed the later update\" covers both a turn
search never returned and one the agent read and misjudged, and only the
first is a retrieval fix. Before building a fix for a misjudged turn,
replay that probe's unchanged context about three times: one run's
misjudgment is often chance. Before crediting a variant run for probes it
fixed, replay both runs' queries on the baseline's data too: the agent
words its queries differently each run, and a reworded query alone can
return the missing turn. Compare the control prompt with the agent's
instructions as well: a control told to answer with the latest position
and mention revisions sets a bar the agent is never given, so a wrongly
stated status can be an instruction gap rather than a retrieval one. When
proposing improvements, check each against the classified failures and
name the probes it would fix and why, such as whether the missing fact
falls inside a candidate verbatim tail; Bob asks for this mapping before
any run. His goal is the feature-off ceiling, so recommend candidate fixes
ahead of a run that only measures noise, such as regrading or rerunning
unchanged code on the whole set: he declines it. Also compare the
sample's full-history control score with the whole set's: a sample the
control answers perfectly understates the regression. When testing a fix
on the probes that failed in one run, rerun the unchanged code on the same
probes too: probes picked for failing tend to recover by chance, so
comparing against the run that selected them overstates the gain.
When reporting results, name each baseline for what it ran: a
feature-off run, such as compaction off, is an unshippable ceiling, not
production, so report production's own measured score separately, and
say how many probes changed grade between two runs of similar code: Bob
reads the best baseline as production otherwise, and a few probes'
difference is run-to-run noise.

When a design copies a budget from a reference implementation, such as
Mentat's ledger for chat compaction, read the reference's whole pipeline
before tuning against that budget: it may depend on parts the port lacks.
Read each hook's gating conditions, not just its registration, before
claiming what runs: a registered hook can be limited to explicit commands.
Mentat's ledger retrieves only on demand: the agent calls ledger_retrieve,
prompted by a per-turn notice beside the request, and a model scores whole
exchanges, returned in source order within 20K tokens, kept in context
until the next compaction. When sizing chat history, remember that the
webapp agent never stores tool output: data-tool-call parts keep only the
tool, args and status, and canonical_messages.py replays each earlier call
with a \"not retained\" placeholder result, so history is user text,
assistant text and tool-call args. When proposing where to put text in
the agent's context, such as retrieved turns or a reminder, give each
option's prompt-cache cost, since Bob asks: text after the cache mark on
the newest user message, like the working-context block, costs only its
own uncached tokens, while unsaved text spliced into earlier history
changes the prefix the next turn reuses and loses that cache.

For deeper troubleshooting see Bradwell's .agents/skills/local-dev/SKILL.md.
Before starting a dev-mode environment on dev EKS (task preview:dev), read
references/dev-mode-environments.md: environments share preview-node memory
and the shared dev ALB's 100-rule quota, and exceeding it breaks shared dev."))

(in-package #:bradwell-dev)

(defvar *repository* (merge-pathnames #P"source/gist/bradwell-monorepo/" (user-homedir-pathname)))
(defvar *lock* (sb-thread:make-mutex :name "Bradwell dev"))
(defvar *running* nil)
(defvar *log* nil)
(defvar *exit* nil)

(defun no-session-p (err)
  "Return true when tmux's ERR means no bradwell-dev session exists."
  (some (lambda (text) (search text err))
        '("no server running" "failed to connect to server" "error connecting to"
          "can't find session" "can't find window")))

(defun panes ()
  (multiple-value-bind (out err exit)
      (run-command (list "tmux" "list-panes" "-s" "-t" "=bradwell-dev" "-F"
                         ;; tmux escapes control characters such as tab in -F output.
                         "#{window_name}|:|#{pane_current_path}|:|#{pane_current_command}|:|#{pane_dead}"))
    (cond ((zerop exit)
           (map 'vector (lambda (line)
                          (destructuring-bind (window directory command dead) (str:split "|:|" line)
                            (obj "window" window "directory" directory "command" command
                                 "dead" (string= dead "1"))))
                (str:split #\Newline out :omit-nulls t)))
          ((no-session-p err) #())
          (t (error "Cannot list Bradwell tmux panes: ~A" err)))))

(defun status ()
  "Return tmux pane details, whether task dev is running, and the last job's log and exit status."
  (let ((panes (panes)))
    (sb-thread:with-mutex (*lock*)
      (obj "running" (plusp (length panes)) "panes" panes "task-dev-running" *running*
           "log" (and *log* (namestring *log*)) "exit-status" (or *exit* 'null)))))

(defun checkout (directory)
  (let* ((root (truename *repository*))
         (worktrees (merge-pathnames #P".worktrees/" root))
         (target (truename (uiop:ensure-directory-pathname directory))))
    (unless (and (uiop:file-exists-p (merge-pathnames #P"Taskfile.yml" target))
                 (or (equal target root) (equal (uiop:pathname-parent-directory-pathname target) worktrees)))
      (error "Expected the Bradwell checkout or a direct worktree root under ~A." worktrees))
    target))

(defun run-dev (target log)
  (unwind-protect
       (multiple-value-bind (out err exit)
           (uiop:run-program '("task" "dev") :directory target :output log
                             :error-output :output :if-output-exists :append :ignore-error-status t)
         (declare (ignore out err))
         (sb-thread:with-mutex (*lock*) (setf *exit* exit))
         (unless (zerop exit) (error "task dev exited ~D; see ~A" exit log)))
    (sb-thread:with-mutex (*lock*) (setf *running* nil))))

(defun start (directory)
  "Start task dev in DIRECTORY after approval. Return the job ID, previous panes and private log path."
  (let* ((target (checkout directory)) (previous (panes)))
    (sb-thread:with-mutex (*lock*)
      (when *running* (error "task dev is already running; see ~A" *log*))
      (uiop:with-temporary-file (:pathname log :prefix "bradwell-task-dev-"
                                 :type "log" :keep t)
        (sb-posix:chmod (namestring log) #o600)
        (let ((job (start-job "Bradwell task dev" (lambda () (run-dev target log))
                              :directory target :detached t)))
          (setf *running* t *log* log *exit* nil)
          (obj "job" job "log" (namestring log) "previous-panes" previous))))))

(defun env-value (raw)
  "Return RAW, a YAML scalar from a workflow env block, as a string."
  (cond ((str:starts-with-p "${{" raw)
         (or (cl-ppcre:register-groups-bind (fallback) ("\\|\\|\\s*'([^']*)'\\s*}}$" raw) fallback)
             (error "No local value for the CI expression ~A." raw)))
        ((and (> (length raw) 1) (str:starts-with-p "'" raw) (str:ends-with-p "'" raw))
         (str:replace-all "''" "'" (subseq raw 1 (1- (length raw)))))
        ((and (> (length raw) 1) (str:starts-with-p "\"" raw) (str:ends-with-p "\"" raw))
         (subseq raw 1 (1- (length raw))))
        (t raw)))

(defun pytest-environment (workflow)
  "Return the env of WORKFLOW's Run pytest step as an alist of names to values.
Signal an error if the step or its env block is missing, or a value has no
local fallback."
  (flet ((indent (line) (or (position #\Space line :test-not #'char=) (length line))))
    (let* ((lines (str:lines workflow))
           (step (member "- name: Run pytest" lines :key #'str:trim :test #'string=))
           (step-indent (and step (indent (first step))))
           env-indent environment)
      (unless step (error "ci-checks.yml has no Run pytest step."))
      (dolist (line (rest step))
        (let ((text (str:trim line)) (column (indent line)))
          (cond ((or (string= text "") (str:starts-with-p "#" text)))
                ((<= column step-indent) (return))
                ((and env-indent (<= column env-indent)) (return))
                (env-indent
                 (cl-ppcre:register-groups-bind (name raw) ("^([A-Za-z0-9_]+):\\s*(.*)$" text)
                   (push (cons name (env-value raw)) environment)))
                ((string= text "env:") (setf env-indent column)))))
      (or (nreverse environment) (error "The Run pytest step has no env.")))))

(defun own-environment (target)
  "Return TARGET's own uv environment path, removing a .venv symlink there.
Worktrees once linked .venv to the main checkout's, so their uv syncs replaced
each other's workspace packages.  Unlinking leaves the link's target intact."
  (let ((venv (uiop:native-namestring (merge-pathnames ".venv" target))))
    (when (ignore-errors (sb-posix:s-islnk (sb-posix:stat-mode (sb-posix:lstat venv))))
      (sb-posix:unlink venv))
    venv))

(defparameter *tarball-script*
  "for tarball in $(git grep -hoE 'vendor/docx-editor/[^\"]+[.]tgz' -- '*package.json' | sort -u); do
  [ -f \"$tarball\" ] || exec npm run setup:docx-editor-tarballs
done"
  "Download the docx-editor tarballs when vendor/ lacks one the manifests name.
npm ci fails on a missing file: dependency unless its cache already holds it.")

(defun test-steps (target service paths)
  "Return the (COMMAND DIRECTORY ENVIRONMENT) steps that test SERVICE in TARGET."
  (let ((directory (merge-pathnames (uiop:ensure-directory-pathname service) target)))
    (cond ((uiop:file-exists-p (merge-pathnames "package.json" directory))
           (append (unless (uiop:directory-exists-p (merge-pathnames "node_modules/" target))
                     (list (list (list "sh" "-c" *tarball-script*) target nil)
                           (list '("npm" "ci") target nil)))
                   (list (list '("npm" "run" "build" "--workspace=packages/public-errors") target nil)
                         ;; The client's suggestion panel imports it.
                         (list '("npm" "run" "build" "--workspace=packages/docx-proposals") target nil)
                         (list '("npm" "run" "build" "--workspace=services/services-common") target nil)
                         (list (append (list "npm" "test" (format nil "--workspace=~A" service))
                                       (and paths (cons "--" paths)))
                               target nil))))
          ((uiop:file-exists-p (merge-pathnames "pyproject.toml" directory))
           (let* ((uv (list (cons "UV_PROJECT_ENVIRONMENT" (own-environment target))))
                  (environment (append uv (pytest-environment
                                           (uiop:read-file-string
                                            (merge-pathnames ".github/workflows/ci-checks.yml" target))))))
             (list (list (if (string= service "services/knowledge-py")
                             ;; CI syncs research-py too for the canonical-content contracts.
                             '("uv" "sync" "--all-extras" "--package" "knowledge-py"
                               "--package" "research-py")
                             '("uv" "sync" "--all-extras"))
                         directory uv)
                   (list (append '("uv" "run" "--no-sync" "pytest" "-m" "not retrieval" "--tb=short")
                                 paths)
                         directory environment))))
          (t (error "~A has neither package.json nor pyproject.toml." service)))))

(defun run-steps (steps)
  "Run STEPS in order, streaming output. Return a summary with the last lines."
  (let ((tail '()) (kept 0))
    (flet ((keep (line)
             (format t "~A~%" line)
             (push line tail)
             (when (> (incf kept) 80) (setf tail (subseq tail 0 80) kept 80))))
      (loop for (command directory environment) in steps
            for exit = (nth-value 2 (run-command command :directory directory :environment environment
                                                         :stream #'keep))
            unless (zerop exit)
              do (return-from run-steps
                   (format nil "FAILED: ~{~A~^ ~} exited ~D~%~{~A~%~}" command exit (reverse tail))))
      (format nil "PASSED~%~{~A~%~}" (reverse (subseq tail 0 (min 20 kept)))))))

(defun test (directory service &key paths)
  "Start a job running SERVICE's tests in worktree DIRECTORY as CI does; return its job ID.
SERVICE is a workspace path such as services/research-py. PATHS are test
files relative to the service (Python) or Jest patterns (TypeScript). The job
result starts with PASSED or FAILED and ends with the last lines of output."
  (let* ((target (checkout directory))
         (service (string-right-trim "/" service))
         (steps (test-steps target service paths)))
    (start-job (format nil "Test ~A" service) (lambda () (run-steps steps)) :directory target)))

(defun output (&key (window "skaffold") (lines 200) pattern)
  "Return recent WINDOW output. LINES is 1–10000; PATTERN is an optional case-insensitive regex."
  (check-type lines (integer 1 10000))
  (unless (member window '("skaffold" "immigration-portal") :test #'string=)
    (error "Choose skaffold or immigration-portal."))
  (multiple-value-bind (out err exit)
      (run-command (list "tmux" "capture-pane" "-p" "-J" "-t" (concatenate 'string "=bradwell-dev:" window)
                         "-S" (princ-to-string (- lines))))
    (unless (zerop exit) (error "Cannot read ~A: ~A" window err))
    (let* ((scanner (and pattern (cl-ppcre:create-scanner pattern :case-insensitive-mode t)))
           (captured (str:split #\Newline (string-right-trim '(#\Newline) out)))
           (selected (if scanner (remove-if-not (lambda (line) (cl-ppcre:scan scanner line)) captured) captured))
           (text (str:join (string #\Newline) selected))
           (bytes (sb-ext:string-to-octets text :external-format :utf-8))
           (start (max 0 (- (length bytes) 50000))))
      (loop while (and (< start (length bytes)) (= #x80 (logand #xc0 (aref bytes start)))) do (incf start))
      (obj "window" window "lines-captured" (length captured) "lines-returned" (length selected)
           "truncated" (plusp start) "output"
           (sb-ext:octets-to-string bytes :external-format :utf-8 :start start)))))
