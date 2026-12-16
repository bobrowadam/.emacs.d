;;;; merge-deploy.lisp --- Bradwell main queue and deployment monitoring

(defpackage #:merge-deploy
  (:use #:cl)
  (:import-from #:mentat-kernel #:run-command #:start-job)
  (:import-from #:mentat-http #:jget #:obj #:parse-json)
  (:export #:inspect-pull #:submit #:watch)
  (:documentation "Bradwell monorepo: inspect a PR, submit its approved head, and watch delivery.

1. Read the GitHub skill. INSPECT-PULL reads live main rules, PR head,
   approval and check state. Report differences from the pilot baseline:
   squash, build concurrency 1, one entry per merge group and one approval.
   CI Status, Require Linear Issue and Integration Tests are required.
   Preview publishing is optional and PR-only. When Bob accepts a bot
   review, gh pr edit PR --add-reviewer tbradwell: a workflow approves
   when tbradwell is requested. A conditional approval such as \"merge if
   an agent reviewed it\" counts once a review session reports the current
   head clean: request tbradwell, wait for APPROVED, then SUBMIT.
2. With Bob's exact merge approval, SUBMIT uses the approved full head SHA.
   Compare INSPECT-PULL's head with the head the last report named: a
   child can push after reporting. If it moved, read git diff -w of the
   new commits and tell Bob what changed with the merge result.
   Queue admission or auto-merge is not a merge. Never bypass the queue,
   rebase just for queue freshness, or delete branches without approval.
   Auto-merge enters the queue only after CI passes on the head, so read
   the required checks before saying the PR is queued. If CI Status fails
   on code main changed since the branch was cut, merge origin/main, fix,
   run the failing check locally and push. Then get approval for the new
   head, SUBMIT that SHA and start a new WATCH: the old job stops with
   pr-head-changed.
3. After submitting, WATCH starts one read-only kernel job
   (7,200 seconds by default). Read the job preview with b, RET. Let the job
   report back. Do not use a subagent or poll from the conversation. The job
   follows queue rebuilds, then the actual merge SHA through Development and
   Production. It does not dispatch, rerun, approve, cancel, roll back, or
   requeue anything. If the PR leaves the queue without merging, inspect and
   report the cause before any retry.

Review Dev's live trigger paths before passing EXPECT-DEPLOY NIL. If the
workflows change, inspect their definitions. Production's run head can be
newer than the deployed source: WATCH verifies the compute-tag checkout
instead. If logs cannot establish the source, it reports that explicitly.
The job checks Slack notification warnings. A successful notification job
does not prove delivery. Do not send test messages without approval.
Pass affected SERVICES for Production error counts. They are log
service.name values, such as golem-service, not service directory names:
an unknown name counts zero errors. List them with
(es:values-of \"logs-*\" \"service.name\" :since \"6h\" :n 40); the index and
:since are required. Use the Elasticsearch
skill to check for startup and recurring failures from deployment start and
distinguish existing noise from regressions. Report unavailable logs as an
incomplete runtime check. A failed Production run can deploy partially;
a later run can reuse its tag with a different digest. If attribution is
unclear, verify the live digest and report later deployments separately.
Report queue/merge state, squash SHA, Development and Production results,
run URLs, Slack outcome and runtime findings separately. Wait for MERGED
before reporting the PR ready for worktree cleanup.

For a PR that changes Terraform, read its CI prod plan before merging or
reviewing; see references/terraform-plan.md."))

(in-package #:merge-deploy)

(defparameter *repository* "bradwell-ai/bradwell-monorepo")
(defparameter *dev-workflow* "deploy-services-dev.yml")
(defparameter *prod-workflow* "deploy-services-prod.yml")
(defparameter *run-fields* "databaseId,headSha,headBranch,status,conclusion,url,createdAt,updatedAt")

(define-condition github-request-error (error)
  ((operation :initarg :operation :reader github-operation)
   (status :initarg :status :reader github-status))
  (:report (lambda (condition stream)
             (format stream "GitHub ~A failed (exit ~A); check the remote state before retrying."
                     (github-operation condition) (github-status condition)))))

(defun gh (operation &rest args)
  (multiple-value-bind (stdout stderr exit) (run-command (cons "gh" args))
    (declare (ignore stderr))
    (unless (eql exit 0) (error 'github-request-error :operation operation :status exit))
    stdout))

(defun gh-json (operation &rest args)
  (parse-json (apply #'gh operation args)))

(defun api-path (suffix)
  (format nil "repos/~A/~A" *repository* suffix))

(defun pr-number (pr)
  (check-type pr (integer 1 *))
  (format nil "~D" pr))

(defun sha-p (value)
  (and (stringp value) (cl-ppcre:scan "^[0-9a-f]{40}\\z" value)))

(defun check-sha (value)
  (unless (sha-p value) (error "Supply the full 40-character lowercase Git commit SHA."))
  value)

(defun require-array (value)
  (unless (and (vectorp value) (not (stringp value)))
    (error "GitHub did not return the expected array."))
  value)

(defun pull-request (pr)
  (gh-json "PR lookup" "pr" "view" (pr-number pr) "--repo" *repository* "--json"
           "number,url,state,isDraft,baseRefName,headRefOid,reviewDecision,mergeable,mergeStateStatus,statusCheckRollup,mergeCommit,mergedAt"))

(defun main-rules ()
  (require-array (gh-json "main rules lookup" "api" (api-path "rules/branches/main"))))

(defun rule (rules type)
  (find type rules :key (lambda (item) (jget item "type")) :test #'equal))

(defun inspect-pull (pr)
  "Return the live PR, main branch rules, and current queue/auto-merge state. Read-only."
  (obj "pull_request" (pull-request pr) "main_rules" (main-rules)
       "merge" (queue-state pr)))

(defun queue-state (pr)
  (let* ((parts (uiop:split-string *repository* :separator '(#\/)))
         (payload
           (gh-json "merge queue lookup" "api" "graphql" "-f"
                    "query=query($owner:String!,$name:String!,$number:Int!){repository(owner:$owner,name:$name){pullRequest(number:$number){state headRefOid baseRefName isDraft mergedAt mergeCommit{oid} autoMergeRequest{enabledAt} mergeQueueEntry{position state headCommit{oid}}}}}"
                    "-f" (format nil "owner=~A" (first parts))
                    "-f" (format nil "name=~A" (second parts))
                    "-F" (format nil "number=~A" (pr-number pr))))
         (pull (jget payload "data" "repository" "pullRequest")))
    (unless (and (not (jget payload "errors")) (hash-table-p pull))
      (error "GitHub did not return current pull request and queue state."))
    pull))

(defun queue-phase (state)
  (cond ((equal "MERGED" (jget state "state")) "merged")
        ((equal "CLOSED" (jget state "state")) "closed")
        ((hash-table-p (jget state "mergeQueueEntry")) "queued")
        ((hash-table-p (jget state "autoMergeRequest")) "auto-merge-enabled")
        (t "not-queued")))

(defun submit (pr approved-head &key approved)
  "Submit PR to the main queue for exactly APPROVED-HEAD, after Bob approves.
Recheck live rules, review and head before writing; return actual queue state.
If a call fails or is cancelled, inspect PR and queue before retrying."
  (unless (eq approved t) (error "Exact user approval is required to submit a merge."))
  (check-sha approved-head)
  (let* ((pull (pull-request pr)) (rules (main-rules))
         (reviews (jget (rule rules "pull_request") "parameters" "required_approving_review_count")))
    (unless (and (equal "OPEN" (jget pull "state")) (equal "main" (jget pull "baseRefName"))
                 (not (jget pull "isDraft")))
      (error "Only an open, non-draft main PR may be submitted."))
    (unless (equal approved-head (jget pull "headRefOid"))
      (error "PR head changed since approval. Do not submit this revision."))
    (unless (rule rules "merge_queue")
      (error "Main no longer requires a merge queue; inspect its rules before proceeding."))
    (unless (and (integerp reviews) (plusp reviews) (equal "APPROVED" (jget pull "reviewDecision")))
      (error "The PR does not have a verified required approval."))
    (when (equal "CONFLICTING" (jget pull "mergeable"))
      (error "The PR has merge conflicts."))
    (let ((state (queue-state pr)))
      (unless (equal approved-head (jget state "headRefOid"))
        (error "PR head changed during preflight. Do not submit this revision."))
      (when (equal "not-queued" (queue-phase state))
        (unless (and (equal "OPEN" (jget state "state"))
                     (equal "main" (jget state "baseRefName"))
                     (not (jget state "isDraft")))
          (error "PR eligibility changed during merge preflight."))
        (gh "merge submission" "pr" "merge" (pr-number pr) "--repo" *repository*
            "--match-head-commit" approved-head)
        (setf state (queue-state pr)))
      (obj "phase" (queue-phase state) "pull_request" state))))

(defun runs (&rest arguments)
  (require-array (apply #'gh-json "workflow run lookup" "run" "list" "--repo" *repository*
                "--json" *run-fields* arguments)))

(defun candidate-runs (pr candidate)
  (when (sha-p candidate)
    (let ((prefix (format nil "gh-readonly-queue/main/pr-~A-" (pr-number pr))))
      (remove-if-not
       (lambda (run)
         (let ((branch (jget run "headBranch")))
           (and (stringp branch) (eql 0 (search prefix branch)))))
       (runs "--event" "merge_group" "--commit" candidate "--limit" "10")))))

(defun completed-p (run)
  (equal "completed" (jget run "status")))

(defun succeeded-p (run)
  (and (completed-p run) (equal "success" (jget run "conclusion"))))

(defun jobs (run)
  (require-array (jget (gh-json "workflow jobs lookup" "api"
                        (api-path (format nil "actions/runs/~D/jobs?per_page=100" (jget run "databaseId"))))
               "jobs")))

(defun job-log (job)
  ;; Tool results never include raw CI logs, which may contain data and ANSI escapes.
  (gh "job log lookup" "api" "--allow-escape-sequences"
      (api-path (format nil "actions/jobs/~D/logs" (jget job "id")))))

(defun checkout-source (log)
  "Return a unique checkout SHA from a compute-tag job's checkout output."
  (let ((pattern "(?m)^\\S+Z \\[command\\][^\\r\\n]+git log -1 --format=%H\\r?\\n\\S+Z ([0-9a-f]{40})\\r?$")
        matches)
    (cl-ppcre:do-register-groups (sha) (pattern log)
      (pushnew sha matches :test #'equal))
    (when (= 1 (length matches)) (first matches))))

(defun production-source (run cache)
  (let ((id (jget run "databaseId")))
    (or (gethash id cache)
        (let ((compute (find "compute-tag" (jobs run) :key (lambda (job) (jget job "name")) :test #'equal)))
          (when (and compute (succeeded-p compute))
            (let ((source (handler-case (checkout-source (job-log compute))
                            (github-request-error () nil))))
              (when source (setf (gethash id cache) source))))))))

(defun production-runs (dev merge-sha cache)
  ;; Do not use --commit for workflow_run: it filters the wrapper's HEAD.
  (remove-if-not (lambda (run) (equal merge-sha (production-source run cache)))
                 (runs "--workflow" *prod-workflow* "--event" "workflow_run"
                       "--branch" "main" "--created" (format nil ">=~A" (jget dev "createdAt"))
                       "--limit" "20")))

(defun slack-notification (prod)
  (handler-case
      (let ((job (find "notify-deploy-success / notify" (jobs prod)
                       :key (lambda (item) (jget item "name")) :test #'equal)))
        (cond ((null job) "not-found")
              ((equal "skipped" (jget job "conclusion")) "skipped")
              ((not (succeeded-p job)) "job-not-successful")
              ;; Match the emitted annotation, not the echoed step script.
              ((search "##[warning]Slack deploy success notification failed" (job-log job))
               "failed-with-warning")
              (t "job-succeeded-no-delivery-warning")))
    (github-request-error () "log-unavailable")))

(defun runtime-logs (prod services)
  (if (null services)
      (obj "status" "not-checked-no-services")
      (handler-case
          (let ((result
                  (es:query (format nil "FROM logs-generic.otel-default | WHERE service.environment == \"prod\" AND severity_number >= 17 AND service.name IN (~{~S~^, ~}) | STATS errors = COUNT(*) BY service.name | SORT errors DESC"
                                    services)
                            :since (jget prod "createdAt"))))
            (obj "status" "error-counts-not-health-verdict" "since" (jget prod "createdAt")
                 "services" (coerce services 'vector)
                 "errors" (map 'vector (lambda (service count) (obj "service" service "count" count))
                               (es:column result "service.name") (es:column result "errors"))))
        (error () (obj "status" "log-check-incomplete")))))

(defun watch-step (pr approved-head expect-deploy cache)
  "Observe once; return an observation and whether it is terminal."
  (let* ((pull (queue-state pr)) (phase (queue-phase pull))
         (entry (jget pull "mergeQueueEntry"))
         (candidate (jget entry "headCommit" "oid"))
         (state (obj "phase" phase "pr" pr "approved_head" approved-head)))
    (cond
      ((not (equal approved-head (jget pull "headRefOid")))
       (setf (gethash "phase" state) "pr-head-changed") (values state t))
      ((equal phase "closed") (values state t))
      ((not (equal phase "merged"))
       (when (equal phase "queued")
         (setf (gethash "queue_state" state) (jget entry "state")
               (gethash "queue_position" state) (jget entry "position")
               (gethash "candidate_sha" state) (or candidate 'null)
               (gethash "candidate_runs" state) (or (candidate-runs pr candidate) #())))
       (values state nil))
      (t
       (let ((merge-sha (check-sha (jget pull "mergeCommit" "oid"))))
         (setf (gethash "merge_sha" state) merge-sha)
         (unless expect-deploy
           (setf (gethash "phase" state) "merged-no-deploy-expected")
           (return-from watch-step (values state t)))
         (let ((dev (jget (runs "--workflow" *dev-workflow* "--event" "push" "--branch" "main"
                                "--commit" merge-sha "--limit" "5") 0)))
           (setf (gethash "phase" state) (if dev "development-running" "waiting-for-development")
                 (gethash "development" state) (or dev 'null))
           (cond ((not (completed-p dev)) (values state nil))
                 ((not (succeeded-p dev))
                  (setf (gethash "phase" state) "development-unsuccessful") (values state t))
                 (t
                  (let* ((matches (production-runs dev merge-sha cache))
                         (prod (when (= (length matches) 1) (aref matches 0))))
                    (setf (gethash "production" state) (or prod 'null)
                          (gethash "phase" state)
                          (cond ((> (length matches) 1) "production-ambiguous")
                                ((null prod) "waiting-for-source-verified-production")
                                ((completed-p prod) "production-completed")
                                (t "production-running")))
                    (values state (or (> (length matches) 1) (completed-p prod))))))))))))

(defun monitor (pr approved-head interval timeout expect-deploy services)
  (let ((cache (make-hash-table)) last last-progress seen-queue)
    (handler-case
        (sb-ext:with-timeout timeout
          (loop
            (multiple-value-bind (state done) (watch-step pr approved-head expect-deploy cache)
              (let ((phase (jget state "phase")))
                (when (equal phase "queued") (setf seen-queue t))
                (when (and seen-queue (equal phase "not-queued"))
                  (setf (gethash "phase" state) "left-queue-without-merge" done t)))
              (setf last state)
              (let* ((phase (jget state "phase"))
                     (candidate (jget state "candidate_sha"))
                     (progress (list phase candidate)))
                (unless (equal last-progress progress)
                  (setf last-progress progress)
                  (format t "PR #~D: ~A~@[ · candidate ~A~]~@[ · merge ~A~]~%" pr phase
                          (when (sha-p candidate) candidate) (jget state "merge_sha"))))
              (when done
                (let ((prod (jget state "production")))
                  (when (completed-p prod)
                    (setf (gethash "slack" state) (slack-notification prod)
                          (gethash "runtime" state) (runtime-logs prod services))))
                (return state)))
            (sleep interval)))
      (sb-ext:timeout () (obj "status" "monitoring-window-ended" "last_observation" (or last 'null)))
      (github-request-error (condition)
        (obj "status" "github-unavailable" "operation" (github-operation condition)
             "last_observation" (or last 'null))))))

(defun watch (pr approved-head &key (interval 30) (timeout 7200) (expect-deploy t) services)
  "Start one read-only monitoring job; return its job ID.
TIMEOUT is the observation window in seconds. Pass SERVICES as a short list
of affected service names to count their Production errors after deployment."
  (pr-number pr)
  (check-sha approved-head)
  (check-type interval (integer 15 300))
  (check-type timeout (integer 15 14400))
  (unless (and (listp services) (<= (length services) 20)
               (every (lambda (name) (and (stringp name) (cl-ppcre:scan "^[A-Za-z0-9_.-]{1,100}\\z" name))) services))
    (error "SERVICES must contain at most 20 literal service names."))
  (start-job (format nil "Watch Bradwell PR #~D through deployment" pr)
             (lambda () (monitor pr approved-head interval timeout expect-deploy services))
             :directory (user-homedir-pathname)))
