;;;; review-workers.lisp --- Parallel read-only CLI workers for PR reviews

(defpackage #:review-workers
  (:use #:cl)
  (:import-from #:mentat-kernel #:run-command #:start-job #:job-result #:emacs-eval #:session-id)
  (:import-from #:mentat-http #:jget #:obj #:parse-json)
  (:export #:fan-out #:collect #:accounts #:session-model #:start-pr-review
           #:*max-parallel* #:*timeout* #:*effort* #:*profile* #:*codex-home*)
  (:documentation "Split a large PR review across parallel read-only CLI workers.

A review session stays the single coordinator, without subagents or
sub-sessions. It slices the diff, fans out workers, then verifies every
lead against the code, deduplicates, runs validation and writes the report
itself, following the repository's .agents/skills/pr-review/SKILL.md.
Worker output is a lead, not a finding. Before recommending changes,
check whether the affected path runs in production, gates releases, or
is opt-in local tooling. Report real defects in optional tooling, but
prefer approve with comments when their impact is limited to the manual
workflow. Assess data handling separately: local stdout can still reach
an agent transcript. If a restriction makes approval safe, state it
explicitly (for example, debug only masked inputs until logs are safe).
The repository's parallel-pr-review skill coordinates the same kind of
review but launches Claude Code subagents after asking. Follow its slicing
and consolidation steps, run each slice through FAN-OUT, and don't ask.
Run validation with (bradwell-dev:test worktree service :paths ...), even
for small reviews that skip FAN-OUT: a review worktree has no environment
of its own, and TEST syncs one as CI does, where a hand-rolled uv run or
npm test in a job fails before any test runs. Start the first TEST job right
after FAN-OUT and read the diff yourself while both run: a worker takes a
few minutes and a fresh worktree's first TEST spends about a minute on
setup, so starting it after COLLECT only adds that wait. Start a second
TEST in the same worktree only after the first finishes: two TEST jobs on a
worktree without node_modules both run npm ci and fail with EEXIST.

  (review-workers:fan-out worktree sha
                          '((\"api/a.ts\" \"api/b.ts\") (\"web/c.tsx\"))
                          :runners '(:claude :codex))
      => job IDs, one per slice and runner
  (review-workers:collect ids)
      => one JSON object per job: runner, files, status, leads, logs

WORKTREE is a detached checkout pinned at SHA, the full reviewed head.
Each slice is a list of repository paths; the job embeds that slice's diff
against :BASE (by default the merge base with origin/main) in its prompt.
Pass the user's review instructions, such as what to look for, as :FOCUS;
every worker's prompt includes them. Runners are :CLAUDE (claude -p with
Read, plus Bash limited to rg and git diff, log and show), :CODEX (codex
exec in its read-only sandbox) and :PI (pi -p with read, grep, find and
ls; a claude-bridge model loads only that Pi package). Workers apply the
repository's .agents/skills/pr-review/SKILL.md for finding criteria and
answer with structured JSON leads.

Workers use the calling Mentat session's model, (SESSION-MODEL), at *EFFORT*
(high) unless the user asks for something else; then pass :MODEL as
\"provider/id\" or :EFFORT to FAN-OUT. :PI runs any Pi model. :CLAUDE takes
only claude-bridge or anthropic models and :CODEX only openai-codex or openai
models; given another provider's model, that runner uses its CLI's default
model, still at :EFFORT. Each record's \"model\" says which model ran, or
\"default\". An \"Astra high review\" is :RUNNERS '(:CODEX) with :MODEL
\"openai-codex/gpt-6.3-astra\" and :EFFORT \"high\".

To re-review a PR after new commits, pass the last reviewed head as :BASE
and only the files changed since then. When those commits are only a merge
of origin/main, first check that the PR's own patch is unchanged (compare
the +/- lines of git diff MERGE-BASE OLD-HEAD with git diff
origin/main...HEAD) and whether the merge touches any PR file. Then point
:FOCUS at how main's changes interact with the PR, since a plain review
of the merge diff only re-reviews main.

Workers use the accounts of the Mentat profile *PROFILE* (Work), never the
kernel's ambient logins. FAN-OUT reads the profile from Emacs at call time:
its Pi directory and its CLAUDE_CONFIG_DIR. Codex uses the profile's
CODEX_HOME, or *CODEX-HOME* when the profile sets none, because ~/.codex
holds Bob's private login. FAN-OUT refuses to start when a requested
runner is not signed in there; (ACCOUNTS) reports each runner's directories and login.
No credential is read, printed or passed on a command line.

At most *MAX-PARALLEL* workers run at once across all fan-outs; the rest wait
in their jobs. Each worker is stopped after *TIMEOUT* seconds. Each job's
completion notice arrives as a message; call COLLECT once all have finished.
Cancel a worker with MENTAT-KERNEL:CANCEL-JOB. Each CLI runs in its JSON event
mode, and its job preview shows one short line per tool call or message.
Prompts, raw event logs (.out) and other output (.stderr) are kept under
~/.local/state/mentat/review-workers/, so transcripts survive worktree
cleanup."))

(in-package #:review-workers)

(defparameter *max-parallel* 4
  "Workers allowed to run at once. Read when the skill loads.")
(defparameter *timeout* 900 "Seconds before a worker is stopped.")
(defparameter *effort* "high"
  "Default reasoning effort: Claude --effort, Codex model_reasoning_effort
and Pi --thinking.")
(defparameter *profile* "Work" "Mentat profile whose accounts workers use.")
(defparameter *codex-home* (merge-pathnames ".codex-work/" (user-homedir-pathname))
  "Codex home used when *PROFILE* sets no CODEX_HOME.")
(defparameter *log-root*
  (merge-pathnames ".local/state/mentat/review-workers/" (user-homedir-pathname)))

(defvar *slots* (sb-thread:make-semaphore :name "review workers" :count *max-parallel*))
(defvar *workers* (make-hash-table :test #'equal :synchronized t)
  "Job ID to worker record.")

(defun git (directory &rest args)
  (multiple-value-bind (out err exit) (run-command (cons "git" args) :directory directory)
    (unless (eql exit 0)
      (error "git ~{~A~^ ~} failed: ~A" args (string-trim '(#\Space #\Newline) err)))
    (string-right-trim '(#\Newline) out)))

(defun prompt (worktree sha base files diff &optional focus)
  (format nil "You are one read-only worker in a parallel review of a pull request.
A coordinating reviewer verifies every lead you report against the code.

Repository checkout: ~A
Reviewed commit: ~A (diff base ~A). The checkout is pinned at this commit.
Do not modify files, run builds or tests, or contact external services.

Your slice:
~{- ~A~%~}
Review the changes in these files, reading any other code you need for
context. Apply the repository's pr-review skill at
.agents/skills/pr-review/SKILL.md for what counts as an actionable finding
and how to judge severity; ignore its report format.
~@[
The coordinator asks you to focus on this, and it overrides the skill
where they conflict:
~A
~]
Reply with only one JSON object in a ```json fence, using an empty array
when you have no findings:
{\"findings\": [{\"severity\": \"...\", \"path\": \"repository-relative path\",
  \"line\": <new-file line at the reviewed commit, inside the diff>,
  \"problem\": \"...\", \"user_impact\": \"...\", \"suggested_fix\": \"...\"}]}

Diff of your slice:
```diff
~A
```
" worktree sha base files focus diff))

(defun profile-environment ()
  "Return the child environment alist for *PROFILE*'s accounts.
A NIL CLAUDE_CONFIG_DIR removes the variable, selecting Claude's default login."
  (let* ((code (format nil "(let* ((p (or (cdr (assoc ~S mentat-pi-profiles))
                (error \"No Mentat profile ~A\")))
         (env (plist-get p :environment))
         (value (lambda (name)
                  (let ((v (alist-get name env nil nil #'equal)))
                    (or (if (functionp v) (funcall v) v) \"\")))))
  (string-join (list (expand-file-name (plist-get p :directory))
                     (funcall value \"CLAUDE_CONFIG_DIR\")
                     (funcall value \"CODEX_HOME\"))
               (string 9)))" *profile* *profile*))
         (text (let ((*read-eval* nil)) (read-from-string (emacs-eval code)))))
    (destructuring-bind (agent claude codex) (uiop:split-string text :separator '(#\Tab))
      (list (cons "PI_CODING_AGENT_DIR" agent)
            (cons "CLAUDE_CONFIG_DIR" (if (string= claude "") nil claude))
            (cons "CODEX_HOME" (uiop:native-namestring
                                (if (string= codex "") *codex-home* codex)))))))

(defun env-value (environment name)
  (cdr (assoc name environment :test #'string=)))

(defun transcript-model (file)
  "Return the model of FILE's last model_change record as \"provider/id\", or NIL."
  (with-open-file (in file :if-does-not-exist nil)
    (when in
      (let ((model nil))
        (loop for line = (read-line in nil)
              while line
              when (search "\"type\":\"model_change\"" line)
                do (let ((record (ignore-errors (parse-json line))))
                     (when (and record (jget record "provider") (jget record "modelId"))
                       (setf model (format nil "~A/~A" (jget record "provider")
                                           (jget record "modelId"))))))
        model))))

(defun session-model ()
  "Return the calling Mentat session's model as \"provider/id\".
Read it from the session's Mentat buffer, or, when no buffer shows the
session, such as a hidden sub-session, from the last model change in its
transcript.  Signal an error naming :MODEL when neither gives one."
  (let* ((id (session-id))
         (found (and id
                     (let ((*read-eval* nil))
                       (read-from-string
                        (emacs-eval
                         (format nil "(or (seq-some
      (lambda (buffer)
        (with-current-buffer buffer
          (let ((session (and (derived-mode-p 'mentat-buffer-mode)
                              mentat--buffer-view
                              (mentat--buffer-session mentat--buffer-view))))
            (and session
                 (equal (mentat--session-session-id session) ~S)
                 mentat--buffer-model-provider
                 (concat mentat--buffer-model-provider \"/\" mentat--buffer-model-id)))))
      (buffer-list))
    (let ((entry (mentat--sessions-find-entry ~S)))
      (and entry (list (mentat--registry-entry-session-file entry)))))" id id))))))
         (model (if (consp found) (transcript-model (first found)) found)))
    (or model
        (error "Cannot determine the model of session ~A; pass :MODEL as \"provider/id\"." id))))

(defun runner-model (runner model)
  "Return the model RUNNER passes for MODEL (\"provider/id\"), or NIL for its default."
  (let* ((slash (position #\/ model))
         (provider (subseq model 0 slash))
         (id (subseq model (1+ slash))))
    (ecase runner
      (:pi model)
      (:claude (and (member provider '("claude-bridge" "anthropic") :test #'string=) id))
      (:codex (and (member provider '("openai-codex" "openai") :test #'string=) id)))))

(defun bridge-model-p (model)
  (eql 0 (search "claude-bridge/" model)))

(defun bridge-extension (environment)
  (uiop:native-namestring
   (merge-pathnames "npm/node_modules/pi-claude-bridge/src/index.ts"
                    (uiop:ensure-directory-pathname (env-value environment "PI_CODING_AGENT_DIR")))))

(defun login (runner environment model)
  "Return RUNNER's login under ENVIRONMENT as a string, or NIL if signed out.
MODEL selects the :PI login."
  (flet ((run (command)
           (multiple-value-bind (out err exit)
               (run-command command :environment environment :directory (user-homedir-pathname))
             (declare (ignore err))
             (and (eql exit 0) out))))
    (ecase runner
      (:claude (let ((status (ignore-errors (parse-json (run '("claude" "auth" "status"))))))
                 (and status (jget status "loggedIn")
                      (format nil "~A (~A, ~A)" (jget status "email") (jget status "orgName")
                              (jget status "subscriptionType")))))
      (:codex (and (uiop:directory-exists-p (env-value environment "CODEX_HOME"))
                   ;; codex login status prints to stderr; exit 0 means signed in.
                   (run '("codex" "login" "status"))
                   "signed in"))
      (:pi (if (bridge-model-p model)
               (and (probe-file (bridge-extension environment)) (login :claude environment model))
               (let ((out (run (list "pi" "auth" "check" "--model" model "--no-refresh"))))
                 (and out (string-trim '(#\Space #\Newline) out))))))))

(defun accounts (&key (runners '(:claude :codex :pi)) (model (session-model)))
  "Return *PROFILE*'s account directories and each runner's login, NIL when signed out."
  (let ((environment (profile-environment)))
    (append (loop for (name . value) in environment collect (list name value))
            (loop for runner in runners collect (list runner (login runner environment model))))))

(defun command (runner worktree environment model effort)
  (let ((id (runner-model runner model)))
    (ecase runner
      ;; Claude Code has no Grep or Glob tool, and an unknown name in --tools
      ;; leaves none. In dontAsk mode Bash runs only the allowed commands,
      ;; without chaining, substitution or redirection.
      (:claude (append '("claude" "-p" "--output-format" "stream-json" "--verbose"
                         "--no-session-persistence" "--permission-mode" "dontAsk"
                         "--strict-mcp-config" "--tools" "Read,Bash"
                         "--allowedTools" "Read" "Bash(rg *)" "Bash(git diff *)"
                         "Bash(git log *)" "Bash(git show *)"
                         "--disallowedTools" "Bash(rg *--pre*)" "Bash(rg *--search-zip*)"
                         "Bash(rg -z*)" "Bash(git diff *--output*)")
                       (when id (list "--model" id))
                       (list "--effort" effort)))
      (:codex (append '("codex" "exec" "--json" "--sandbox" "read-only" "--ephemeral"
                        "--color" "never")
                      (when id (list "-m" id))
                      (list "-c" (format nil "model_reasoning_effort=~S" effort)
                            "-C" (uiop:native-namestring worktree) "-")))
      (:pi (append (list "pi" "-p" "--mode" "json" "--no-session" "--no-extensions")
                   (when (bridge-model-p model) (list "-e" (bridge-extension environment)))
                   (list "--model" model "--thinking" effort "--tools" "read,grep,find,ls"))))))

(defun events (text)
  "Return the JSON objects among TEXT's lines, skipping other lines."
  (with-input-from-string (lines text)
    (loop for line = (read-line lines nil)
          while line
          for event = (and (eql 0 (position #\{ line)) (ignore-errors (parse-json line)))
          when (hash-table-p event) collect event)))

(defun texts (content)
  "Return the text parts of a message CONTENT vector, joined."
  (format nil "~{~A~}" (loop for part across (or content #())
                             when (equal (jget part "type") "text") collect (jget part "text"))))

(defun final-text (runner events)
  "Return the worker's final reply from RUNNER's EVENTS."
  (ecase runner
    (:claude (let ((result (find "result" events :key (lambda (e) (jget e "type")) :test #'equal :from-end t)))
               (unless result (error "Claude sent no result event."))
               (when (jget result "is_error")
                 (error "Claude reported an error: ~A" (jget result "result")))
               (jget result "result")))
    (:codex (loop for e in (reverse events)
                  for item = (jget e "item")
                  when (and (equal (jget e "type") "item.completed")
                            (equal (jget item "type") "agent_message"))
                    return (jget item "text")))
    (:pi (loop for e in (reverse events)
               for message = (jget e "message")
               when (and (equal (jget e "type") "message_end")
                         (equal (jget message "role") "assistant"))
                 return (or (jget message "errorMessage") (texts (jget message "content")))))))

(defun snippet (text &optional (limit 160))
  (let ((flat (string-trim " " (cl-ppcre:regex-replace-all "\\s+" (or text "") " "))))
    (if (> (length flat) limit) (format nil "~A…" (subseq flat 0 limit)) flat)))

(defun tool-line (name arguments)
  (format nil "~A ~A" name
          (snippet (format nil "~{~A~^ ~}"
                           (loop for key in '("command" "file_path" "path" "pattern" "glob")
                                 for value = (and (hash-table-p arguments) (jget arguments key))
                                 when value collect value)))))

(defun progress (runner event)
  "Return readable preview lines for one of RUNNER's JSON EVENTS."
  (let ((type (jget event "type")))
    (ecase runner
      (:claude
       (cond ((equal type "assistant")
              (loop for part across (jget (jget event "message") "content")
                    for kind = (jget part "type")
                    when (equal kind "tool_use")
                      collect (tool-line (jget part "name") (jget part "input"))
                    when (and (equal kind "text") (string/= (snippet (jget part "text")) ""))
                      collect (format nil "› ~A" (snippet (jget part "text")))))
             ((equal type "result")
              (list (format nil "~:[done~;error~] after ~A turns"
                            (jget event "is_error") (jget event "num_turns"))))))
      (:codex
       (let ((item (jget event "item")))
         (cond ((and (equal type "item.started") (equal (jget item "type") "command_execution"))
                (list (format nil "$ ~A" (snippet (cl-ppcre:regex-replace
                                                   "\\A\\S+ -lc '(.*)'\\z" (jget item "command") "\\1")))))
               ((and (equal type "item.completed") (equal (jget item "type") "agent_message"))
                (list (format nil "› ~A" (snippet (jget item "text")))))
               ((member type '("error" "turn.failed") :test #'equal)
                (list (format nil "error: ~A" (snippet (or (jget event "message")
                                                            (jget (jget event "error") "message"))))))
               ((equal type "turn.completed") (list "done")))))
      (:pi
       (let ((message (jget event "message")))
         (cond ((equal type "tool_execution_start")
                (list (tool-line (jget event "toolName") (jget event "args"))))
               ((and (equal type "message_end") (equal (jget message "role") "assistant"))
                (let ((text (or (jget message "errorMessage") (texts (jget message "content")))))
                  (when (string/= (snippet text) "")
                    (list (format nil "› ~A" (snippet text))))))
               ((equal type "agent_end") (list "done"))))))))

(defclass line-sink (sb-gray:fundamental-character-output-stream)
  ((buffer :initform (make-string-output-stream) :reader buffer)
   (function :initarg :function :reader sink-function))
  (:documentation "Output stream that calls FUNCTION with each complete line."))

(defmethod sb-gray:stream-write-char ((sink line-sink) char)
  (if (char= char #\Newline)
      (funcall (sink-function sink) (get-output-stream-string (buffer sink)))
      (write-char char (buffer sink)))
  char)

(defmethod sb-gray:stream-line-column ((sink line-sink)) nil)

(defun json-text (text)
  "Return the last ```json block in TEXT, or its outermost braces."
  (let ((fences (cl-ppcre:all-matches-as-strings "(?s)```json\\s*\\n(.*?)```" text)))
    (if fences
        (cl-ppcre:regex-replace "(?s)\\A```json\\s*\\n(.*?)```\\z" (car (last fences)) "\\1")
        (let ((start (position #\{ text)) (end (position #\} text :from-end t)))
          (and start end (< start end) (subseq text start (1+ end)))))))

(defun extract-leads (runner text)
  "Return the findings vector in RUNNER's raw event log TEXT, or NIL and an error string."
  (handler-case
      (let ((text (final-text runner (events text))))
        (let* ((json (or (and (stringp text) (json-text text))
                         (error "No JSON object in the output.")))
               (findings (jget (parse-json json) "findings")))
          (unless (and (vectorp findings) (not (stringp findings)))
            (error "The output has no findings array."))
          findings))
    (error (condition) (values nil (princ-to-string condition)))))

(defun run-worker (record runner worktree timeout environment model effort)
  "Run one worker under the concurrency limit; return its status string."
  (let ((output (jget record "output")) (errors (jget record "stderr")))
    (sb-thread:wait-on-semaphore *slots*)
    (unwind-protect
         (with-open-file (events output :direction :output :if-exists :supersede)
           (with-open-file (other errors :direction :output :if-exists :supersede)
             (let* ((preview *standard-output*)
                    (*standard-output*
                      (make-instance
                       'line-sink
                       :function (lambda (line)
                                   ;; Stderr arrives interleaved; JSON lines are events.
                                   (let ((event (and (eql 0 (position #\{ line))
                                                     (ignore-errors (parse-json line)))))
                                     (write-line line (if event events other))
                                     (dolist (text (if event
                                                       (ignore-errors (progress runner event))
                                                       (remove "" (list (snippet line)) :test #'equal)))
                                       (write-line text preview))
                                     (finish-output preview))))))
               (handler-case
                   (sb-ext:with-timeout timeout
                     (let ((exit (nth-value 2 (run-command (command runner worktree environment model effort)
                                                           :input (uiop:read-file-string (jget record "prompt"))
                                                           :environment environment
                                                           :stream t
                                                           :directory worktree))))
                       (if (eql exit 0) "completed" (format nil "exit ~A" exit))))
                 (sb-ext:timeout () (format nil "timed out after ~D seconds" timeout))))))
      (sb-thread:signal-semaphore *slots*))))

(defun fan-out (worktree sha slices &key (runners '(:claude :codex)) base focus
                                         (model (session-model)) (effort *effort*))
  "Start one read-only worker job per slice in SLICES and runner in RUNNERS.
WORKTREE must be checked out at SHA, the full reviewed commit. SLICES is a
list of lists of repository paths. BASE defaults to the merge base of SHA
and origin/main. MODEL is \"provider/id\" and EFFORT a level such as high;
see the package documentation. FOCUS is an optional instruction from the
user, such as what to look for, added to every worker's prompt. Return the job IDs. Signal an error if HEAD is not SHA, a
slice has no diff, or a runner is not signed in to *PROFILE*'s account."
  (let* ((worktree (uiop:ensure-directory-pathname (truename worktree)))
         (head (git worktree "rev-parse" "HEAD"))
         (timeout *timeout*)
         (environment (profile-environment)))
    (unless (equal head sha)
      (error "~A is at ~A, not the reviewed SHA ~A." worktree head sha))
    (dolist (runner runners)
      (unless (login runner environment model)
        (error "~(~A~) is not signed in for the ~A profile; see (review-workers:accounts)."
               runner *profile*)))
    (let* ((base (or base (git worktree "merge-base" "origin/main" sha)))
           (directory (merge-pathnames
                       (format nil "~A-~A/"
                               (multiple-value-bind (s m h d mo y) (decode-universal-time (get-universal-time))
                                 (format nil "~D~2,'0D~2,'0D-~2,'0D~2,'0D~2,'0D" y mo d h m s))
                               (subseq sha 0 12))
                       *log-root*))
           (diffs (loop for files in slices
                        for diff = (apply #'git worktree "diff" "--no-color" base sha "--" files)
                        when (string= diff "") do (error "No diff for slice ~S." files)
                        collect diff)))
      (ensure-directories-exist directory)
      (loop for files in slices
            for diff in diffs
            for index from 1
            nconc (loop for runner in runners
                        collect
                        (let* ((stem (format nil "~2,'0D-~(~A~)" index runner))
                               (path (lambda (type) (uiop:native-namestring
                                                     (merge-pathnames (format nil "~A.~A" stem type) directory))))
                               (record (obj "runner" (string-downcase runner) "slice" index
                                            "files" (coerce files 'vector) "sha" sha "base" base
                                            "prompt" (funcall path "prompt.md")
                                            "output" (funcall path "out")
                                            "stderr" (funcall path "stderr")
                                            "profile" *profile*
                                            "model" (or (runner-model runner model) "default")
                                            "effort" effort
                                            "environment" (let ((table (obj)))
                                                            (loop for (name . value) in environment
                                                                  do (setf (gethash name table) (or value 'null)))
                                                            table)))
                               ;; Loop variables change before the job reads them.
                               (runner runner)
                               (index index))
                          (alexandria:write-string-into-file
                           (prompt (uiop:native-namestring worktree) sha base files diff focus)
                           (jget record "prompt"))
                          (let ((id (start-job
                                     (format nil "Review worker ~A slice ~D (~A)" runner index (subseq sha 0 7))
                                     (lambda ()
                                       (let ((status (run-worker record runner worktree timeout environment model effort)))
                                         (setf (gethash "outcome" record) status)
                                         (format nil "~A slice ~D: ~A. Output: ~A"
                                                 runner index status (jget record "output"))))
                                     :directory worktree)))
                            (setf (gethash id *workers*) record)
                            id)))))))

(defun collect (ids)
  "Return a vector with one JSON object per job ID in IDS: its job ID, runner,
slice, files, job status, worker outcome (completed, exit N or timed out),
leads and log paths. A job still running has no leads; an unparseable output
has an error instead. Leads are unverified. To wait within one turn, call
MENTAT-KERNEL:WAIT-JOB on each ID first rather than polling COLLECT: completion
notices arrive only after the turn ends."
  (map 'vector
       (lambda (id)
         (let ((record (or (gethash id *workers*) (error "Unknown review worker job ~A." id)))
               (result (obj "job" id)))
           (multiple-value-bind (text status) (job-result id)
             (maphash (lambda (key value) (setf (gethash key result) value)) record)
             (setf (gethash "status" result) status
                   (gethash "result" result) text)
             (when (and (equal status "completed") (probe-file (jget record "output")))
               (multiple-value-bind (leads error)
                   (extract-leads (intern (string-upcase (jget record "runner")) :keyword)
                                  (uiop:read-file-string (jget record "output")))
                 (if error
                     (setf (gethash "error" result) error)
                     (setf (gethash "leads" result) leads)))))
           result))
       ids))

(mentat-kernel:define-skill-helper start-pr-review
    (number &key (repository "bradwell-ai/bradwell-monorepo")
                 (checkout "/Users/bob/source/gist/bradwell-monorepo")
                 (model "claude-bridge/claude-opus-5-5"))
  "Start a review sub-session of the calling session for PR NUMBER.
Check the PR head out detached with WORKTREE:CREATE-REVIEW in CHECKOUT, a
clone of REPOSITORY, and start a MODEL session there that claims
github-pr:REPOSITORY#NUMBER and replies to the caller.  Its handoff points
to the repository's pr-review skill and, for large changes,
parallel-pr-review with FAN-OUT on :CLAUDE; asks for permalinks at the
reviewed SHA anchored on diff lines; and forbids GitHub posts, code
changes, merges and cleanup.  Return (NUMBER SHA SESSION-ID).  Callers
mark inbox items read themselves.  Other sessions start reviews too, such
as a task session reviewing Bob's own PR: find a PR's review session with
(SESSIONS:SEARCH-SESSIONS \"NUMBER\") and reuse or clean up only those
whose parent_id is the caller."
  (let* ((pr (multiple-value-bind (output errors status)
                 (run-command (list "gh" "pr" "view" (princ-to-string number) "--repo" repository
                                    "--json" "title,author,changedFiles,additions,deletions"))
               (unless (zerop status) (error "gh pr view ~A failed: ~A" number errors))
               (parse-json output)))
         (review (worktree:create-review checkout number))
         (directory (jget review "directory"))
         (sha (jget review "sha"))
         (session
           (sessions:create
            directory :name (format nil "Review PR ~A" number) :parent (session-id) :reply t
            :model model
            :subjects (list (format nil "github-pr:~A#~A" (string-downcase repository) number))
            :handoff (format nil "Review https://github.com/~A/pull/~A (~S by ~A; ~A files, +~A/-~A). Your cwd ~A is a detached checkout of the PR head ~A.

- Read and follow .agents/skills/pr-review/SKILL.md for the report format and what counts as a finding. If the change is large, follow .agents/skills/parallel-pr-review/SKILL.md to slice it, but run slices with review-workers:fan-out using :runners '(:claude) (read (doc 'review-workers)); no subagents, no confirmation needed.
- Name the full reviewed SHA; confirm the live head still matches before reporting.
- Link findings as GitHub permalinks at the reviewed SHA, anchored on new-file lines inside the diff (the nearest changed line if the cause is outside, linking the outside location).
- Run long validation (tests, type checks, read-only queries) as kernel jobs and wait for them; see (doc 'github) for review validation. Run only the smallest covering tests; write no committed tests.
- Write the full report, overview first, as your own final reply. Then send me one peer message with only the verdict, finding counts by severity and any decision Bob must make. No progress messages.
- Post nothing to GitHub, and make no code changes, merges, deployments or cleanup."
                             repository number (jget pr "title") (jget pr "author" "login")
                             (jget pr "changedFiles") (jget pr "additions") (jget pr "deletions")
                             directory sha))))
    (list number sha (jget session "session_id"))))
