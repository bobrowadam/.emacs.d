;;;; watch.lisp --- Bounded, read-only GitHub Actions watches

(in-package #:github)

(defconstant +watch-run-limit+ 1000)

(define-condition watch-deadline (error) ())

(defun watch-time-left (deadline)
  (/ (- deadline (get-internal-real-time)) internal-time-units-per-second))

(defun watch-deadline-after (seconds)
  (+ (get-internal-real-time) (ceiling (* seconds internal-time-units-per-second))))

(defun watch-read-output (pipe limit)
  (let ((buffer (make-string 4096)) truncated)
    (values (with-output-to-string (out)
              (loop for count = (read-sequence buffer pipe)
                    while (plusp count)
                    for keep = (min limit count)
                    do (write-string buffer out :end keep)
                       (decf limit keep)
                       (when (< keep count) (setf truncated t))))
            truncated)))

(defun watch-gh (deadline limit &rest args)
  "Read at most LIMIT characters from gh, draining the rest. Kill and reap on unwind."
  (let ((remaining (watch-time-left deadline)) process)
    (unless (plusp remaining) (error 'watch-deadline))
    (sb-sys:without-interrupts
      (unwind-protect
           (handler-case
               (sb-sys:with-local-interrupts
                 (sb-ext:with-timeout (min 20 remaining)
                   ;; Install cleanup before making the child interruptible.
                   (sb-sys:without-interrupts
                     (setf process
                           (uiop:launch-program
                            (cons "gh" args) :input nil :output :stream :error-output :output
                            :external-format '(:utf-8 :replacement #\?)
                            :environment (mentat-kernel:child-environment
                                          '(("GH_PROMPT_DISABLED" . "1")
                                            ("GH_NO_UPDATE_NOTIFIER" . "1")
                                            ("GH_NO_EXTENSION_UPDATE_NOTIFIER" . "1")
                                            ("NO_COLOR" . "1") ("GH_DEBUG" . nil))))))
                   (multiple-value-bind (output truncated)
                       (watch-read-output (uiop:process-info-output process) limit)
                     (values output (uiop:wait-process process) truncated))))
             (sb-ext:timeout ()
               (if (<= remaining 20)
                   (error 'watch-deadline)
                   (error "gh ~{~A~^ ~} exceeded its 20-second process limit." (subseq args 0 2)))))
        (when process
          (when (uiop:process-alive-p process)
            (uiop:terminate-process process :urgent t))
          (uiop:wait-process process)
          (uiop:close-streams process))))))

(defparameter *watch-sensitive-line*
  (cl-ppcre:create-scanner
   (concatenate 'string
                "(?i:authorization|password|passwd|secret|credential|cookie|token|api.?key|private.?key"
                "|gh[pousr]_[a-z0-9]+|github_pat_|xox[baprs]-|AKIA[A-Z0-9]{16}|ASIA[A-Z0-9]{16}"
                "|eyJ[a-z0-9_-]+\\.[a-z0-9_-]+\\.|://[^\\s/]+@|\\b(?:bearer|basic)\\s+[a-z0-9+/=_-]+"
                "|[?&](?:sig|signature|key|code)=)|\\b[A-Z_][A-Z_0-9]*\\s*=")))

(defun watch-safe-line (line)
  (let ((safe (mentat-kernel::scrub
               (remove-if (lambda (char) (or (< (char-code char) 32) (= (char-code char) 127)))
                          (substitute #\Space #\Tab line)))))
    (if (cl-ppcre:scan *watch-sensitive-line* safe)
        "[credential-like line redacted]"
        (subseq safe 0 (min 220 (length safe))))))

(defun watch-excerpt (output &optional truncated)
  "Return a short diagnostic excerpt, not a raw log. Redaction is best-effort."
  (if (search "PRIVATE KEY-----" output :test #'char-equal)
      "[excerpt withheld: possible private key]"
      (let* (;; Never report the partial line cut at the input cap.
             (lines (str:lines output))
             (lines (remove-if-not #'str:non-blank-string-p (if truncated (butlast lines) lines)))
             (diagnostics (remove-if-not
                           (lambda (line) (cl-ppcre:scan "(?i)(error|fail|exception|fatal)" line))
                           lines)))
        (with-output-to-string (out)
          (when truncated (write-line "[log input capped]" out))
          (dolist (line (last (or diagnostics lines) 8))
            (write-line (watch-safe-line line) out))))))

(defun watch-retryable-http-status (output)
  ;; gh run list/view report REST errors on stderr, possibly with a command prefix.
  (cl-ppcre:register-groups-bind ((#'parse-integer status))
      ("\\bHTTP ([0-9]{3})(?:[: ]|$)" output)
    (when (member status '(500 502 503 504)) status)))

(defun watch-json (deadline &rest args)
  (loop for retry from 1
        for delay in '(1 2 nil)
        do (multiple-value-bind (output status truncated) (apply #'watch-gh deadline 1048576 args)
             (when (eql status 0)
               (when truncated (error "GitHub run metadata exceeded the output limit."))
               (return (handler-case (parse-json output)
                         (error () (error "gh returned invalid run metadata.")))))
             (let ((http-status (and delay (watch-retryable-http-status output))))
               (unless http-status
                 (error "gh ~{~A~^ ~} exited ~A.~%~A"
                        (subseq args 0 2) status (watch-excerpt output truncated)))
               (let ((remaining (watch-time-left deadline)))
                 (unless (plusp remaining) (error 'watch-deadline))
                 (format t "GitHub poll HTTP ~D; retry ~D/2.~%" http-status retry)
                 (sleep (min delay remaining))
                 (unless (plusp (watch-time-left deadline)) (error 'watch-deadline)))))))

(defun watch-runs (repository sha ids deadline)
  (let ((fields "databaseId,headSha,attempt,status,conclusion,url,workflowName"))
    (if sha
        (let ((runs (watch-json deadline "run" "list" "--repo" repository "--commit" sha
                                "--limit" (write-to-string +watch-run-limit+) "--json" fields)))
          (unless (and (vectorp runs) (not (stringp runs)) (< (length runs) +watch-run-limit+)
                       (every (lambda (run) (equalp sha (jget run "headSha"))) runs))
            (error "GitHub returned an incomplete or mismatched run list for ~A." sha))
          (coerce runs 'list))
        (loop for id in ids
              for run = (watch-json deadline "run" "view" (write-to-string id)
                                    "--repo" repository "--json" (concatenate 'string fields ",jobs"))
              unless (eql id (jget run "databaseId"))
                do (error "GitHub returned a different run than ~D." id)
              collect run))))

(defun watch-complete-p (run)
  (equal (jget run "status") "completed"))

(defun watch-passed-p (run)
  (member (jget run "conclusion") '("success" "skipped" "neutral") :test #'equal))

(defun watch-status (runs)
  (cond ((null runs) :no-runs)
        ((not (every #'watch-complete-p runs)) :timeout)
        ((every #'watch-passed-p runs) :passed)
        (t :failed-ci)))

(defun watch-run-key (run)
  (list (jget run "databaseId") (jget run "attempt")))

(defun watch-progress-state (item)
  (when item
    (let ((conclusion (jget item "conclusion")))
      (cons (jget item "status")
            (and (str:non-blank-string-p conclusion) conclusion)))))

(defun watch-job-progress (jobs previous-jobs)
  (loop for job across jobs
        for previous = (find (jget job "databaseId") previous-jobs
                             :key (lambda (item) (jget item "databaseId")))
        for before = (watch-progress-state previous)
        for after = (watch-progress-state job)
        unless (equal before after)
          do (format t "  ~A: ~@[~A -> ~]~A~%" (watch-safe-line (jget job "name"))
                     (or (cdr before) (car before)) (or (cdr after) (car after)))))

(defun watch-progress (run previous jobs-p)
  (let* ((same-attempt (equal (watch-run-key run) (watch-run-key previous)))
         (state (watch-progress-state run)))
    (unless (and same-attempt (equal state (watch-progress-state previous)))
      (multiple-value-bind (second minute hour) (decode-universal-time (get-universal-time))
        (let ((name (jget run "workflowName")))
          (format t "~2,'0D:~2,'0D:~2,'0D ~A ~D attempt ~D: ~A~@[ / ~A~]~%"
                  hour minute second
                  (if (str:non-blank-string-p name) (watch-safe-line name) "Workflow")
                  (jget run "databaseId") (jget run "attempt") (car state) (cdr state)))))
    (when jobs-p
      (watch-job-progress (or (jget run "jobs") #())
                          (and same-attempt (jget previous "jobs"))))))

(defun watch-failed-log (repository run deadline)
  (handler-case
      (multiple-value-bind (output status truncated)
          (watch-gh deadline 65536 "run" "view" (write-to-string (jget run "databaseId"))
                    "--repo" repository "--attempt" (write-to-string (jget run "attempt"))
                    "--log-failed")
        (if (eql status 0)
            (let ((excerpt (watch-excerpt output truncated)))
              (if (str:non-blank-string-p excerpt) excerpt "No failed step output."))
            (format nil "Failed log unavailable (gh exit ~D)." status)))
    (watch-deadline () "Failed log unavailable within time budget.")
    (error () "Failed log unavailable (local gh error).")))

(defun watch-checks-loop (repository sha ids deadline interval)
  (let ((runs (make-hash-table)) (logs (make-hash-table :test #'equal)) polled deadline-hit issue)
    (handler-case
        (loop while (plusp (watch-time-left deadline))
              do (dolist (run (watch-runs repository sha ids deadline))
                   (let ((id (jget run "databaseId")))
                     (unless (and (typep id '(integer 1)) (typep (jget run "attempt") '(integer 1))
                                  (str:non-blank-string-p (jget run "url"))
                                  (str:non-blank-string-p (jget run "status"))
                                  (or (not (watch-complete-p run))
                                      (str:non-blank-string-p (jget run "conclusion"))))
                       (error "GitHub returned incomplete run metadata."))
                     (watch-progress run (gethash id runs) ids)
                     (setf (gethash id runs) run)))
                 (setf polled t)
                 (let ((log-deadline (if sha (min deadline (watch-deadline-after 5)) deadline)))
                   (loop for run being the hash-values of runs
                         for key = (watch-run-key run)
                         while (plusp (watch-time-left log-deadline))
                         when (and (watch-complete-p run) (not (watch-passed-p run))
                                   (not (gethash key logs)))
                           do (setf (gethash key logs) (watch-failed-log repository run log-deadline))))
                 ;; Exact IDs have no registration ambiguity; SHA discovery never exits early.
                 (when (and ids (every (lambda (id) (watch-complete-p (gethash id runs))) ids))
                   (return))
                 (sleep (max 0 (min interval (watch-time-left deadline)))))
      (watch-deadline () (setf deadline-hit t))
      (error (condition) (setf issue condition)))
    (let* ((ordered (sort (loop for run being the hash-values of runs collect run)
                          #'< :key (lambda (run) (jget run "databaseId"))))
           (status (cond (issue :github-error)
                         ((or deadline-hit (not polled)) :timeout)
                         (t (watch-status ordered)))))
      (format t "CI for ~A (~A): ~A~%" repository (or sha ids) status)
      (when issue (format t "~A~%" issue))
      (dolist (run ordered)
        (format t "~A — ~A~@[ / ~A~]~%" (jget run "url") (jget run "status")
                (and (watch-complete-p run) (jget run "conclusion")))
        (when (and (watch-complete-p run) (not (watch-passed-p run)))
          (format t "~A~%" (or (gethash (watch-run-key run) logs) "Failed log unavailable before deadline."))))
      status)))

(defun watch-checks (repository &key head-sha run-ids (timeout 1800) (interval 15))
  "Start a cancellable, read-only Actions job for REPOSITORY (owner/repo).
Provide exactly one full HEAD-SHA or a nonempty list of exact RUN-IDS.
TIMEOUT and INTERVAL are seconds. Returns the job ID for CANCEL-JOB.

A SHA watch polls for the full TIMEOUT even if the first runs pass, because
more workflows can register later, so never WAIT-JOB on it: that blocks the
turn for the whole TIMEOUT. The job reports back on its own; report `gh pr
checks` now, even when asked for the CI result. Exact RUN-IDS finish as soon
as all runs finish. Metadata requests retry HTTP 500, 502, 503 and 504 up to twice
within the deadline.

The job's result is :passed, :failed-ci, :no-runs, :timeout or
:github-error. A deadline reached while retrying yields :timeout; other API
errors or a spent retry limit yield :github-error. Success, skipped and
neutral conclusions pass; every other terminal conclusion fails. An
incomplete watch can still show individual failures. Reports include run
URLs, conclusions, and short, best-effort redacted failed-step log
excerpts. Results cover only the Actions runs seen, not external checks,
branch protection or merge readiness. See
https://cli.github.com/manual/gh_run_list and
https://cli.github.com/manual/gh_run_view."
  (unless (and (stringp repository) (cl-ppcre:scan "\\A[A-Za-z0-9_.-]+/[A-Za-z0-9_.-]+\\z" repository))
    (error "Provide an explicit owner/repo."))
  (unless (if head-sha
              (and (null run-ids) (stringp head-sha) (= (length head-sha) 40)
                   (every (lambda (char) (digit-char-p char 16)) head-sha))
              (and (consp run-ids) (null (cdr (last run-ids)))
                   (every (lambda (id) (typep id '(integer 1))) run-ids)))
    (error "Provide either a full 40-digit :head-sha or a nonempty list of positive :run-ids."))
  (check-type timeout (real (0)))
  (check-type interval (real (0)))
  (let ((deadline (watch-deadline-after timeout))
        (sha (and head-sha (string-downcase head-sha)))
        (ids (remove-duplicates run-ids)))
    (mentat-kernel:start-job (format nil "Watch Actions in ~A" repository)
                            (lambda () (watch-checks-loop repository sha ids deadline interval)))))
