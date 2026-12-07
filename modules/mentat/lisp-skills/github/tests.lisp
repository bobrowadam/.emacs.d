;;;; tests.lisp --- GitHub inbox and Actions watch tests

(defpackage #:github-tests
  (:use #:cl)
  (:import-from #:mentat-http #:jget #:obj)
  (:export #:run-tests))

(in-package #:github-tests)

(defun node (number &key reviews decision)
  (obj "number" number "title" (format nil "PR ~D" number)
       "url" (format nil "https://github.com/o/r/pull/~D" number)
       "isDraft" nil "author" (obj "login" "alice") "repository" (obj "nameWithOwner" "o/r")
       "headRefName" (format nil "Feature-~D" number) "headRepository" (obj "nameWithOwner" "Fork/R")
       "reviewDecision" (or decision 'null)
       "latestReviews" (obj "nodes" (coerce reviews 'vector))))

(defun review (id state login)
  (obj "id" id "state" state "submittedAt" "2026-11-27T10:00:00Z"
       "url" (format nil "https://github.com/o/r/pull/9#~A" id)
       "author" (if login (obj "login" login) 'null)))

(defun data (&key direct requested assigned authored)
  (flet ((search-result (nodes) (obj "issueCount" (length nodes) "nodes" (coerce nodes 'vector))))
    (obj "viewer" (obj "login" "bob")
         "direct" (search-result direct) "requested" (search-result requested)
         "assigned" (search-result assigned) "authored" (search-result authored))))

(defun kinds (old new)
  (mapcar (lambda (event) (list (jget event "kind") (jget event "number") (jget event "actor")))
          (github::snapshot-events (github::snapshot old) (github::snapshot new) "T")))

(defun check (expected actual)
  (assert (equal expected actual) () "Expected ~S, got ~S." expected actual))

(defun test-review-requests ()
  ;; A team request, then the same PR requested directly, are two events;
  ;; staying requested is none.
  (check '(("team-review-requested" 1 "alice") ("review-requested" 2 "alice"))
         (kinds (data) (data :requested (list (node 1) (node 2)) :direct (list (node 2)))))
  (check '(("review-requested" 1 "alice"))
         (kinds (data :requested (list (node 1)))
                (data :requested (list (node 1)) :direct (list (node 1)))))
  (check '() (kinds (data :requested (list (node 1))) (data :requested (list (node 1)))))
  ;; Leaving and re-entering the search is a new request.
  (check '(("team-review-requested" 1 "alice"))
         (kinds (data) (data :requested (list (node 1))))))

(defun test-assignments ()
  (check '(("assigned" 3 "alice")) (kinds (data) (data :assigned (list (node 3)))))
  (check '() (kinds (data :assigned (list (node 3))) (data :assigned (list (node 3))))))

(defun test-reviews ()
  (let ((before (data :authored (list (node 9 :reviews (list (review "r1" "COMMENTED" "carol")))))))
    ;; A reviewer's newer review replaces the old one under a new ID; Bob's
    ;; own reviews, pending reviews and ghost authors' dismissals are skipped.
    ;; The new approval stands in for pr-approved on the same PR.
    (check '(("approved" 9 "carol") ("changes-requested" 9 "dave"))
           (kinds before
                  (data :authored (list (node 9 :decision "APPROVED"
                                                :reviews (list (review "r2" "APPROVED" "carol")
                                                               (review "r3" "CHANGES_REQUESTED" "dave")
                                                               (review "r4" "COMMENTED" "bob")
                                                               (review "r5" "PENDING" "erin")
                                                               (review "r6" "DISMISSED" nil)))))))
    (check '() (kinds before before))
    ;; Without a new approving review in the poll, pr-approved is the fallback,
    ;; and another PR's approval does not suppress it.
    (check '(("commented" 9 "dave") ("pr-approved" 9 nil))
           (kinds before
                  (data :authored (list (node 9 :decision "APPROVED"
                                                :reviews (list (review "r1" "COMMENTED" "carol")
                                                               (review "r7" "COMMENTED" "dave")))))))
    (check '(("approved" 8 "carol") ("pr-approved" 9 nil))
           (kinds (data :authored (list (node 8) (node 9)))
                  (data :authored (list (node 8 :reviews (list (review "r8" "APPROVED" "carol")))
                                        (node 9 :decision "APPROVED")))))
    ;; An already approved PR does not repeat pr-approved.
    (let ((approved (data :authored (list (node 9 :decision "APPROVED")))))
      (check '() (kinds approved approved)))))

(defun test-truncation ()
  (let ((data (data :assigned (list (node 1)))))
    (setf (gethash "issueCount" (jget data "assigned")) 60)
    (check '("assigned") (nth-value 1 (github::snapshot data)))))

(defun test-subscriptions ()
  (flet ((kept (rules repository kind)
           (and (github::subscribed-p (obj "repository" repository "kind" kind)
                                      (github::check-subscriptions rules))
                t)))
    (let ((rules '((:repositories ("acme/*") :kinds :all)
                   (:repositories ("bob/tool") :kinds ("approved" "pr-approved")))))
      (check '(t t nil nil nil)
             (list (kept rules "acme/api" "commented")
                   (kept rules "Bob/Tool" "approved")
                   (kept rules "bob/tool" "commented")
                   (kept rules "acme-labs/api" "assigned")
                   (kept '() "acme/api" "assigned"))))
    (dolist (rules '(((:repositories ("acme") :kinds :all))
                     ((:repositories :all :kinds ("approval")))
                     ((:kinds :all))))
      (assert (handler-case (progn (github::check-subscriptions rules) nil) (error () t))
              () "Expected ~S to be rejected." rules))))

(defun test-persistence ()
  ;; A first poll records a baseline; the next poll reports only changes and
  ;; the inbox survives a reread of the state file.
  (let* ((directory (uiop:ensure-directory-pathname
                     (format nil "/tmp/github-inbox-test-~D/" (random 1000000 (make-random-state t)))))
         (github::*state-file* (uiop:subpathname directory "inbox.json"))
         (github::*event-hooks* '())
         (github::*subscriptions* '((:repositories :all :kinds :all)))
         (github::*last-poll* nil) (github::*last-error* nil) (github::*truncated* '())
         (github::*last-delivery-error* nil)
         (first (data :requested (list (node 1))))
         (second (data :requested (list (node 1)) :assigned (list (node 2)))))
    (unwind-protect
         (progn
           (check '() (github::record-poll first))
           (check '("assigned") (mapcar (lambda (event) (jget event "kind"))
                                        (github::record-poll second)))
           (check '() (github::record-poll second))
           (check '("assigned") (map 'list (lambda (event) (jget event "kind")) (github:inbox)))
           (check '() (coerce (github:inbox :kinds '("approved")) 'list))
           ;; An unsubscribed event is dropped, and a later subscription does
           ;; not bring it back.
           (let ((github::*subscriptions* '((:repositories ("other/*") :kinds :all))))
             (check '() (github::record-poll (data :assigned (list (node 2) (node 3))))))
           (check '() (github::record-poll (data :assigned (list (node 2) (node 3)))))
           ;; A malformed subscription fails the poll before it saves, so the
           ;; event is still reported once the rule is fixed.
           (let ((github::*subscriptions* '((:repositories "o/r" :kinds :all))))
             (assert (handler-case (progn (github::record-poll (data :assigned (list (node 4)))) nil)
                       (error () t))))
           (check '("assigned") (mapcar (lambda (event) (jget event "kind"))
                                        (github::record-poll (data :assigned (list (node 4))))))
           ;; Delivery sends undelivered events oldest first, keeps them when
           ;; Emacs fails, and sends each one once it succeeds.
           (let ((sent '()))
             (check 0 (github::deliver-pending :deliver (lambda (items) (declare (ignore items))
                                                         (error "Emacs is closed."))))
             (assert github::*last-delivery-error*)
             (check 2 (github::deliver-pending :deliver (lambda (items) (push items sent))))
             (check '(("o/r#2 PR 2" "Assigned" nil) ("o/r#4 PR 4" "Assigned" nil))
                    (mapcar (lambda (item) (list (getf item :title) (getf item :kind) (getf item :urgent)))
                            (first sent)))
             ;; Subjects name the PR and its head branch, which links sessions.
             (check '("github-pr:o/r#2" "git-branch:github.com/fork/r:Feature-2")
                    (getf (first (first sent)) :subjects))
             (check 0 (github::deliver-pending :deliver (lambda (items) (push items sent))))
             (check 1 (length sent))
             (check nil github::*last-delivery-error*)))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defun test-inbox-refresh ()
  (assert (not (github::poller-running-p)))
  (let* ((directory (uiop:ensure-directory-pathname
                     (format nil "/tmp/github-refresh-test-~D/" (random 1000000 (make-random-state t)))))
         (state-file github::*state-file*)
         (fetch (symbol-function 'github::fetch))
         (deliver (symbol-function 'mentat-emacs:deliver-inbox))
         (log-event (symbol-function 'mentat-kernel:log-event))
         (entered (sb-thread:make-semaphore))
         (release (sb-thread:make-semaphore))
         (fetches 0)
         (sent nil)
         (refresh nil))
    (flet ((refresh-error ()
             (handler-case (progn (github::request-inbox-refresh) nil)
               (error (condition) (princ-to-string condition)))))
      (unwind-protect
           (progn
             (assert (search "not running" (github::request-inbox-refresh)))
             (setf github::*state-file* (uiop:subpathname directory "inbox.json")
                   (symbol-function 'mentat-kernel:log-event) (constantly nil)
                   (symbol-function 'github::fetch)
                   (lambda ()
                     (case (incf fetches)
                       (1 (sb-thread:signal-semaphore entered)
                          (assert (sb-thread:wait-on-semaphore release :timeout 5))
                          (data :assigned (list (node 2))))
                       (2 (error "mock fetch failed"))
                       (otherwise (data :assigned (list (node 2) (node 3))))))
                   (symbol-function 'mentat-emacs:deliver-inbox)
                   (lambda (items)
                     (when (= fetches 3) (error "mock delivery failed"))
                     (push (mapcar (lambda (item) (getf item :title)) items) sent)))
             (github::record-poll (data))
             (github::start-poller)
             (assert (sb-thread:wait-on-semaphore entered :timeout 5))
             (setf refresh (sb-thread:make-thread #'github::request-inbox-refresh))
             (sb-ext:with-timeout 5
               (loop until (sb-thread:with-mutex (github::*poller-lock*) github::*refresh-request*)
                     do (sleep 0.001)))
             (check "Inbox refresh already in progress" (github::request-inbox-refresh))
             (sb-thread:signal-semaphore release)
             (check "Inbox refreshed from GitHub: 1 new item" (sb-thread:join-thread refresh :timeout 5))
             (check 1 fetches)
             ;; The idle poller wakes immediately, even during its backoff.
             (assert (search "mock fetch failed" (refresh-error)))
             (assert (search "mock delivery failed" (refresh-error)))
             (check "Inbox refreshed from GitHub: 1 new item" (github::request-inbox-refresh))
             (check 4 fetches)
             (check '(("o/r#3 PR 3") ("o/r#2 PR 2")) sent))
        (sb-thread:signal-semaphore release)
        (github::stop-poller)
        (when (and refresh (sb-thread:thread-alive-p refresh))
          (sb-thread:join-thread refresh :default nil :timeout 5))
        (setf github::*state-file* state-file
              (symbol-function 'github::fetch) fetch
              (symbol-function 'mentat-emacs:deliver-inbox) deliver
              (symbol-function 'mentat-kernel:log-event) log-event)
        (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore)))))

(defun test-watch ()
  (flet ((run (id status conclusion)
           (obj "databaseId" id "attempt" 1 "status" status "conclusion" conclusion
                "url" (format nil "https://github.com/o/r/actions/runs/~D" id)
                "workflowName" "CI" "jobs" (vector (obj "databaseId" 10 "name" "build" "status" status)))))
    (let ((passed (run 1 "completed" "success"))
          (failed (run 2 "completed" "failure"))
          (pending (run 2 "in_progress" "")))
      (check :no-runs (github::watch-status nil))
      (check :timeout (github::watch-status (list passed pending)))
      (check :passed (github::watch-status (list passed (run 2 "completed" "skipped"))))
      (check :failed-ci (github::watch-status (list passed failed)))
      (let ((poll (symbol-function 'github::watch-runs))
            (clock (symbol-function 'github::watch-time-left))
            (log (symbol-function 'github::watch-failed-log))
            (samples (list nil (list passed) (list passed failed) (list passed failed)))
            (fetches 0))
        (unwind-protect
             (progn
               (setf (symbol-function 'github::watch-runs) (lambda (&rest args) (declare (ignore args)) (pop samples))
                     (symbol-function 'github::watch-time-left) (lambda (deadline) (declare (ignore deadline)) (if samples 1 0))
                     (symbol-function 'github::watch-failed-log) (lambda (&rest args) (declare (ignore args)) (incf fetches) "diagnostic"))
               (let ((report (with-output-to-string (*standard-output*)
                               (check :failed-ci (github::watch-checks-loop "o/r" "sha" nil 0 0)))))
                 (check 1 (length (cl-ppcre:all-matches-as-strings "CI 1 attempt 1: completed / success" report)))
                 (check 1 (length (cl-ppcre:all-matches-as-strings "CI 2 attempt 1: completed / failure" report)))
                 (assert (not (search "build:" report)))
                 (assert (search "/actions/runs/2" report))
                 (assert (search "diagnostic" report))
                 (check 1 fetches)
                 (check nil samples))
               (setf samples '(nil)
                     (symbol-function 'github::watch-runs) (lambda (&rest args) (declare (ignore args)) (error "gh error")))
               (let ((*standard-output* (make-broadcast-stream)))
                 (check :github-error (github::watch-checks-loop "o/r" "sha" nil 0 0))
                 ;; A deadline during discovery must not turn an earlier pass into success.
                 (setf samples (list (list passed))
                       (symbol-function 'github::watch-time-left) (constantly 1)
                       (symbol-function 'github::watch-runs)
                       (lambda (&rest args)
                         (declare (ignore args))
                         (if samples (pop samples) (error 'github::watch-deadline))))
                 (check :timeout (github::watch-checks-loop "o/r" "sha" nil 0 0))))
          (setf (symbol-function 'github::watch-runs) poll
                (symbol-function 'github::watch-time-left) clock
                (symbol-function 'github::watch-failed-log) log))))))

(defun test-watch-progress ()
  (flet ((run (attempt status conclusion job-status job-conclusion &optional started-at)
           (obj "databaseId" 7 "attempt" attempt "status" status "conclusion" conclusion
                "url" "https://github.com/o/r/actions/runs/7" "workflowName" "Deploy production"
                "jobs" (vector (obj "databaseId" 8 "name" "deploy-client" "status" job-status
                                    "conclusion" job-conclusion "startedAt" started-at)))))
    (let ((poll (symbol-function 'github::watch-json))
          (samples (list (run 1 "in_progress" "" "in_progress" "")
                         (run 1 "in_progress" "" "in_progress" "" "2026-11-27T21:00:00Z")
                         (run 1 "in_progress" "" "completed" "success")
                         (run 2 "in_progress" "" "in_progress" "")
                         (run 2 "completed" "success" "completed" "success"))))
      (unwind-protect
           (progn
             (setf (symbol-function 'github::watch-json)
                   (lambda (deadline &rest args)
                     (declare (ignore deadline))
                     (check '("run" "view" "7" "--repo" "o/r" "--json") (butlast args))
                     (assert (member "workflowName" (str:split "," (car (last args))) :test #'equal))
                     (assert (member "jobs" (str:split "," (car (last args))) :test #'equal))
                     (or (pop samples) (error "Unexpected extra poll."))))
             (let ((report (with-output-to-string (*standard-output*)
                             (check :passed (github::watch-checks-loop
                                             "o/r" nil '(7) (github::watch-deadline-after 5) 0)))))
               (check nil samples)
               (check '("Deploy production 7 attempt 1: in_progress"
                        "  deploy-client: in_progress"
                        "  deploy-client: in_progress -> success"
                        "Deploy production 7 attempt 2: in_progress"
                        "  deploy-client: in_progress"
                        "Deploy production 7 attempt 2: completed / success"
                        "  deploy-client: in_progress -> success"
                        "CI for o/r ((7)): PASSED"
                        "https://github.com/o/r/actions/runs/7 — completed / success")
                      (with-input-from-string (stream report)
                        (loop for line = (read-line stream nil) while line
                              collect (if (cl-ppcre:scan "^[0-9]{2}:[0-9]{2}:[0-9]{2} " line)
                                          (subseq line 9) line))))))
        (setf (symbol-function 'github::watch-json) poll)))))

(defun test-watch-retries ()
  (let ((gh (symbol-function 'github::watch-gh))
        (clock (symbol-function 'github::watch-time-left)))
    (flet ((watch (samples expected &key sha expires)
             (let ((expiry-checks 0))
               (setf (symbol-function 'github::watch-gh)
                     (lambda (&rest args)
                       (declare (ignore args))
                       (values-list (or (pop samples) (error "Unexpected extra gh call."))))
                     (symbol-function 'github::watch-time-left)
                     (lambda (deadline)
                       (declare (ignore deadline))
                       (cond ((not (and expires (null samples))) 20)
                             ((= (incf expiry-checks) 1) 1/1000)
                             (t 0))))
               (prog1 (with-output-to-string (*standard-output*)
                        (check expected (github::watch-checks-loop "o/r" sha (unless sha '(7)) 0 0)))
                 (check nil samples))))
           (metadata (status conclusion &optional sha)
             (let ((run (obj "databaseId" 7 "attempt" 1 "status" status "conclusion" conclusion
                             "headSha" sha "url" "https://github.com/o/r/actions/runs/7"
                             "workflowName" "CI")))
               (list (mentat-http:to-json (if sha (vector run) run)) 0))))
      (unwind-protect
           (let* ((http-500 '("failed to get runs: HTTP 500: Internal Server Error" 1))
                  (pending (metadata "in_progress" ""))
                  (report (watch (list pending http-500 pending (metadata "completed" "success")) :passed)))
             (check 1 (length (cl-ppcre:all-matches-as-strings "GitHub poll HTTP 500; retry 1/2" report)))
             (check 1 (length (cl-ppcre:all-matches-as-strings "CI 7 attempt 1: in_progress" report)))
             (check 1 (length (cl-ppcre:all-matches-as-strings "CI 7 attempt 1: completed / success" report)))
             (assert (search "/actions/runs/7 — completed / success" report))
             (let ((report (watch '(("HTTP 403: Forbidden (not an HTTP 500: error)" 1)) :github-error)))
               (assert (search "HTTP 403: Forbidden" report))
               (assert (not (search "; retry" report))))
             (let ((report (watch (list http-500 http-500 http-500) :github-error)))
               (check 2 (length (cl-ppcre:all-matches-as-strings "; retry" report)))
               (assert (search "gh run view exited 1" report)))
             ;; Exhaust the deadline during backoff, with no extra gh call and
             ;; no false success from the previously observed completed run.
             (let ((report (watch (list (metadata "completed" "success" "sha") http-500)
                                  :timeout :sha "sha" :expires t)))
               (assert (search "GitHub poll HTTP 500; retry 1/2" report))
               (assert (search "/actions/runs/7 — completed / success" report))))
        (setf (symbol-function 'github::watch-gh) gh
              (symbol-function 'github::watch-time-left) clock)))))

(defun test-watch-redaction ()
  (let ((excerpt (github::watch-excerpt
                  (format nil "Error: could not build~%Error: password=example-sensitive~%Error: ghp_exampletoken~%partial-sensitive") t)))
    (assert (search "could not build" excerpt))
    (assert (search "redacted" excerpt))
    (dolist (value '("example-sensitive" "ghp_exampletoken" "partial-sensitive"))
      (assert (not (search value excerpt)))))
  (assert (not (search "key-body" (github::watch-excerpt
                                    (format nil "-----BEGIN PRIVATE KEY-----~%key-body~%"))))))

(defun test-diff-lines ()
  (let ((patch (format nil "@@ -3,4 +3,5 @@ header~% keep~%-old~%+new~%+added~% tail~%\\ No newline at end of file~%@@ -20 +21,2 @@~% x~%+y")))
    (check '(3 4 5 6 21 22) (github::diff-lines patch "RIGHT"))
    (check '(3 4 5 20) (github::diff-lines patch "LEFT"))))

(defun test-review-operation ()
  ;; Valid findings resolve against the session directory; invalid ones fail
  ;; before anything reaches Emacs.
  (let ((finding '(:file "src/a.lisp" :line 3 :name "N" :start-line 2 :end-line 4
                   :description "D" :symbols ("f") :narration "S")))
    (check (namestring (merge-pathnames "src/a.lisp" (mentat-kernel:session-directory)))
           (jget (github::review-operation finding) "file"))
    (dolist (bad (list (list* :line 5 finding)
                       (list* :name "" finding)
                       (list* :symbols '(1) finding)))
      (assert (handler-case (progn (github::review-operation bad) nil) (error () t))
              () "Expected ~S to be rejected." bad))))

(defun run-tests ()
  (test-diff-lines)
  (test-review-operation)
  (test-review-requests)
  (test-assignments)
  (test-reviews)
  (test-truncation)
  (test-subscriptions)
  (test-persistence)
  (test-inbox-refresh)
  (test-watch)
  (test-watch-progress)
  (test-watch-retries)
  (test-watch-redaction)
  :passed)
