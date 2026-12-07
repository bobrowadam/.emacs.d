;;;; inbox.lisp --- Poll GitHub for pull requests that need Bob's attention

;;; One poller thread runs in the shared kernel.  Each poll reads four
;;; searches in one GraphQL query, reduces them to a snapshot, compares it
;;; with the saved snapshot and appends the differences to the inbox.  The
;;; snapshot and inbox are saved together, so a restart neither repeats nor
;;; loses events.  The first poll, with no saved snapshot, only records one.

(in-package #:github)

(defvar *poll-interval* 120 "Seconds between successful polls.")
(defparameter *max-backoff* 900 "Longest wait, in seconds, after failed polls.")
(defparameter *inbox-limit* 500 "Events kept in the saved inbox.")
(defparameter *search-limit* 50 "Pull requests read from each search.")

(defparameter *event-kinds*
  '("review-requested" "team-review-requested" "assigned"
    "approved" "changes-requested" "commented" "pr-approved")
  "Every kind of inbox event.")

(defvar *subscriptions* '((:repositories :all :kinds :all))
  "Which events the inbox keeps: a list of rules, each a plist with
:REPOSITORIES, a list of \"owner/name\" or \"owner/*\" patterns, and :KINDS,
a list of event kinds from *EVENT-KINDS*.  Either may be :ALL.  An event is
kept when any rule matches both its repository and kind.  Changes apply to
later events only.")

(defvar *urgent-kinds* '("review-requested")
  "Event kinds Emacs announces with the urgent sound.")

(defparameter *kind-labels*
  '(("review-requested" . "Review requested") ("team-review-requested" . "Team review requested")
    ("assigned" . "Assigned") ("approved" . "Approved")
    ("changes-requested" . "Changes requested") ("commented" . "Reviewed")
    ("pr-approved" . "PR approved"))
  "The inbox label of each event kind.")

(defvar *event-hooks* '()
  "Functions called from the poller thread with each poll's new events.
Each receives a list of event objects, oldest first, after the inbox is
saved.  Errors are logged and do not stop the poll.  Keep hooks fast.")

(defvar *poll-lock* (sb-thread:make-mutex :name "GitHub poll"))
(defvar *poller-lock* (sb-thread:make-mutex :name "GitHub poller"))
(defvar *poller-wake* (sb-thread:make-waitqueue :name "GitHub poller wake"))
(defvar *poller* nil)
(defvar *poller-stop* nil)
(defvar *refresh-request* nil
  "Under *POLLER-LOCK*, a semaphore and result for a waiting inbox refresh.")
(defvar *last-poll* nil)
(defvar *last-error* nil)
(defvar *truncated* '())
(defvar *last-delivery-error* nil)

(defparameter *query* "query($n: Int!) {
  viewer { login }
  direct: search(type: ISSUE, first: $n, query: \"is:open is:pr archived:false user-review-requested:@me\") { issueCount nodes { ...pr } }
  requested: search(type: ISSUE, first: $n, query: \"is:open is:pr archived:false review-requested:@me\") { issueCount nodes { ...pr } }
  assigned: search(type: ISSUE, first: $n, query: \"is:open is:pr archived:false assignee:@me\") { issueCount nodes { ...pr } }
  authored: search(type: ISSUE, first: $n, query: \"is:open is:pr archived:false author:@me\") {
    issueCount
    nodes { ...pr ... on PullRequest { reviewDecision latestReviews(first: 50) { nodes { id state submittedAt url author { login } } } } }
  }
}
fragment pr on PullRequest { number title url isDraft author { login } repository { nameWithOwner }
  headRefName headRepository { nameWithOwner } }")

(defun now ()
  (multiple-value-bind (second minute hour day month year) (decode-universal-time (get-universal-time) 0)
    (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0DZ" year month day hour minute second)))

(defun text (value) (and (stringp value) value))

(defvar *state-file* nil "The inbox state file, when not the default.")

(defun state-file ()
  (or *state-file*
      (uiop:subpathname (or (uiop:getenv-absolute-directory "XDG_STATE_HOME")
                        (uiop:subpathname (user-homedir-pathname) ".local/state/"))
                    "mentat/github-inbox.json")))

(defun read-state ()
  "Return the saved state object, or NIL when nothing was saved yet."
  (let ((file (state-file)))
    (when (probe-file file)
      (parse-json (uiop:read-file-string file)))))

(defun write-state (state)
  "Save STATE atomically, readable only by Bob."
  (let* ((file (state-file))
         (temporary (make-pathname :type "tmp" :defaults file)))
    (ensure-directories-exist file)
    (with-open-file (out temporary :direction :output :if-exists :supersede
                                   :external-format :utf-8)
      (write-string (to-json state) out))
    (sb-posix:chmod (uiop:native-namestring temporary) #o600)
    (rename-file temporary file)))

(defun fetch ()
  "Read the four searches from GitHub and return the response's data object."
  (let ((response (parse-json (gh nil "api" "graphql" "-F" (format nil "n=~D" *search-limit*)
                                  "-f" (format nil "query=~A" *query*)))))
    (when (jget response "errors")
      (error "GitHub GraphQL failed: ~A" (or (text (jget response "errors" 0 "message")) "unknown error")))
    (jget response "data")))

(defun pull (node)
  (obj "repository" (jget node "repository" "nameWithOwner") "number" (jget node "number")
       "title" (jget node "title") "url" (jget node "url")
       "author" (text (jget node "author" "login")) "draft" (eq t (jget node "isDraft"))
       "branch" (text (jget node "headRefName"))
       "head_repository" (text (jget node "headRepository" "nameWithOwner"))))

(defun search-nodes (data name)
  (coerce (or (jget data name "nodes") #()) 'list))

(defun snapshot (data)
  "Reduce the GraphQL DATA to what the next poll compares against.
Return the snapshot and the names of searches that returned only some matches."
  (let ((direct (make-hash-table :test #'equal))
        (requested (obj)) (assigned (obj)) (authored (obj)))
    (dolist (node (search-nodes data "direct"))
      (setf (gethash (jget node "url") direct) t))
    (dolist (node (search-nodes data "requested"))
      (let ((entry (pull node)))
        (setf (gethash "direct" entry) (gethash (jget node "url") direct)
              (gethash (jget node "url") requested) entry)))
    ;; A direct request found only by the narrower search is still a request.
    (dolist (node (search-nodes data "direct"))
      (unless (gethash (jget node "url") requested)
        (let ((entry (pull node)))
          (setf (gethash "direct" entry) t (gethash (jget node "url") requested) entry))))
    (dolist (node (search-nodes data "assigned"))
      (setf (gethash (jget node "url") assigned) (pull node)))
    (dolist (node (search-nodes data "authored"))
      (let ((entry (pull node)) (reviews (obj)))
        (loop for review across (or (jget node "latestReviews" "nodes") #())
              do (setf (gethash (jget review "id") reviews)
                       (obj "state" (jget review "state") "author" (text (jget review "author" "login"))
                            "submitted_at" (text (jget review "submittedAt")) "url" (jget review "url"))))
        (setf (gethash "decision" entry) (text (jget node "reviewDecision"))
              (gethash "reviews" entry) reviews
              (gethash (jget node "url") authored) entry)))
    (values (obj "login" (jget data "viewer" "login") "review_requested" requested
                 "assigned" assigned "authored" authored)
            (loop for name in '("direct" "requested" "assigned" "authored")
                  when (> (or (jget data name "issueCount") 0) (length (search-nodes data name)))
                    collect name))))

(defun event (kind pull detected &key (actor (jget pull "author")) at url key)
  (obj "id" (format nil "~A ~A ~A" kind (jget pull "url") (or key detected))
       "kind" kind "repository" (jget pull "repository") "number" (jget pull "number")
       "title" (jget pull "title") "url" (or url (jget pull "url"))
       "actor" actor "at" (or at detected) "detected_at" detected
       "branch" (jget pull "branch") "head_repository" (jget pull "head_repository")))

(defun sorted-entries (table)
  "TABLE's values in a stable order, so a poll reports its events predictably."
  (let ((keys '()))
    (when (hash-table-p table)
      (maphash (lambda (key value) (declare (ignore value)) (push key keys)) table))
    (mapcar (lambda (key) (gethash key table)) (sort keys #'string<))))

(defun snapshot-events (old new detected)
  "Return the events from snapshot OLD to snapshot NEW, detected at DETECTED.
Review requests and assignments are reported when a pull request enters the
search; reviews on Bob's pull requests when a new review ID appears; and
pr-approved when the review decision becomes APPROVED, unless the same poll
reported an approving review on that pull request."
  (let ((login (jget new "login")) (events '()))
    (dolist (entry (sorted-entries (jget new "review_requested")))
      (let ((before (jget old "review_requested" (jget entry "url"))))
        (cond ((and (jget entry "direct") (not (and before (jget before "direct"))))
               (push (event "review-requested" entry detected) events))
              ((not before)
               (push (event "team-review-requested" entry detected) events)))))
    (dolist (entry (sorted-entries (jget new "assigned")))
      (unless (jget old "assigned" (jget entry "url"))
        (push (event "assigned" entry detected) events)))
    (dolist (entry (sorted-entries (jget new "authored")))
      (let ((before (jget old "authored" (jget entry "url"))) (approved nil))
        (maphash (lambda (id review)
                   (let ((kind (cdr (assoc (jget review "state")
                                           '(("APPROVED" . "approved")
                                             ("CHANGES_REQUESTED" . "changes-requested")
                                             ("COMMENTED" . "commented"))
                                           :test #'equal))))
                     (when (and kind (not (equal (jget review "author") login))
                                (not (jget before "reviews" id)))
                       (when (equal kind "approved") (setf approved t))
                       (push (event kind entry detected :actor (jget review "author") :key id
                                    :at (jget review "submitted_at") :url (jget review "url"))
                             events))))
                 (jget entry "reviews"))
        (when (and (not approved) (equal (jget entry "decision") "APPROVED")
                   (not (equal (jget before "decision") "APPROVED")))
          (push (event "pr-approved" entry detected :actor nil) events))))
    (nreverse events)))

(defun check-subscriptions (rules)
  "Signal an error describing the first malformed rule in RULES."
  (unless (listp rules) (error "GitHub subscriptions must be a list of rules."))
  (dolist (rule rules rules)
    (destructuring-bind (&key (repositories nil repositories-p) (kinds nil kinds-p)) rule
      (unless (and repositories-p kinds-p)
        (error "GitHub subscription ~S needs :repositories and :kinds." rule))
      (unless (or (eq repositories :all)
                  (and (consp repositories)
                       (every (lambda (pattern) (and (stringp pattern) (= (count #\/ pattern) 1)))
                              repositories)))
        (error "GitHub subscription ~S: :repositories is :all or a list of owner/name or owner/* patterns." rule))
      (unless (or (eq kinds :all)
                  (and (consp kinds) (subsetp kinds *event-kinds* :test #'equal)))
        (error "GitHub subscription ~S: :kinds is :all or a list of ~{~A~^, ~}." rule *event-kinds*)))))

(defun repository-matches-p (pattern repository)
  (let ((owner (subseq pattern 0 (position #\/ pattern))))
    (if (string= pattern (format nil "~A/*" owner))
        (and (> (length repository) (1+ (length owner)))
             (string-equal owner repository :end2 (length owner))
             (char= #\/ (char repository (length owner))))
        (string-equal pattern repository))))

(defun subscribed-p (event rules)
  (some (lambda (rule)
          (destructuring-bind (&key repositories kinds) rule
            (and (or (eq repositories :all)
                     (some (lambda (pattern) (repository-matches-p pattern (jget event "repository")))
                           repositories))
                 (or (eq kinds :all) (member (jget event "kind") kinds :test #'equal)))))
        rules))

(defun run-event-hooks (events)
  (dolist (hook *event-hooks*)
    (handler-case (funcall hook events)
      (error (condition)
        (format *error-output* "~&GitHub inbox hook ~S failed: ~A~%" hook condition)))))

(defun record-poll (data)
  "Record the GraphQL DATA of one poll and return its new events."
  (sb-thread:with-recursive-lock (*poll-lock*)
    (multiple-value-bind (new truncated) (snapshot data)
      (let* ((rules (check-subscriptions *subscriptions*))
             (state (read-state))
             (old (jget state "snapshot"))
             (detected (now))
             (events (if (and (hash-table-p old) (equal (jget old "login") (jget new "login")))
                         (remove-if-not (lambda (event) (subscribed-p event rules))
                                        (snapshot-events old new detected))
                         '()))
             (inbox (append (reverse events) (coerce (or (jget state "events") #()) 'list))))
        (write-state (obj "version" 1 "snapshot" new
                          "events" (coerce (subseq inbox 0 (min *inbox-limit* (length inbox))) 'vector)))
        (setf *last-poll* detected *last-error* nil *truncated* truncated)
        (when events (run-event-hooks events))
        events))))

(defun event-subjects (event)
  "Return the inbox subjects EVENT is about: its pull request and, when
known, the head branch, which links it to Mentat sessions on that branch."
  (let ((repository (text (jget event "repository")))
        (head (text (jget event "head_repository")))
        (branch (text (jget event "branch"))))
    (append (when repository
              (list (format nil "github-pr:~(~A~)#~D" repository (jget event "number"))))
            (when (and head branch)
              (list (format nil "git-branch:github.com/~(~A~):~A" head branch))))))

(defun inbox-item (event)
  "Return EVENT as a Mentat inbox item."
  (list :id (format nil "github ~A" (jget event "id"))
        :source "GitHub"
        :kind (or (cdr (assoc (jget event "kind") *kind-labels* :test #'equal)) (jget event "kind"))
        :title (format nil "~A#~D ~A" (jget event "repository") (jget event "number") (jget event "title"))
        :actor (text (jget event "actor"))
        :url (text (jget event "url"))
        :time (text (jget event "at"))
        :urgent (and (member (jget event "kind") *urgent-kinds* :test #'equal) t)
        :subjects (event-subjects event)))

(defun deliver-pending (&key (deliver #'mentat-emacs:deliver-inbox))
  "Send saved events Emacs has not accepted yet to the Mentat inbox, oldest
first, and mark them delivered.  Return how many were sent.  When Emacs
cannot take them, keep them for the next call and record the error."
  (sb-thread:with-recursive-lock (*poll-lock*)
    (let* ((state (read-state))
           (pending (reverse (remove-if (lambda (event) (eq t (jget event "delivered")))
                                        (coerce (or (jget state "events") #()) 'list)))))
      (handler-case
          (progn
            (when pending
              (funcall deliver (mapcar #'inbox-item pending))
              (dolist (event pending) (setf (gethash "delivered" event) t))
              (write-state state))
            (setf *last-delivery-error* nil)
            (length pending))
        (error (condition)
          (setf *last-delivery-error* (list (now) (princ-to-string condition)))
          0)))))

(defun poll-once ()
  "Poll GitHub once and return the new events, oldest first.
The first poll, or the first after the GitHub login changes, records a
baseline and returns no events."
  (record-poll (fetch)))

(defun request-inbox-refresh ()
  "Wake the existing poller and return its result, joining a poll already underway.
Only the separate request thread waits; never call this from the poller."
  (let ((request
          (sb-thread:with-mutex (*poller-lock*)
            (unless (and (poller-running-p) (not *poller-stop*))
              (return-from request-inbox-refresh
                "Inbox refresh unavailable: the GitHub poller is not running"))
            (when *refresh-request*
              (return-from request-inbox-refresh "Inbox refresh already in progress"))
            (setf *refresh-request* (list (sb-thread:make-semaphore)))
            (sb-thread:condition-notify *poller-wake*)
            *refresh-request*)))
    (unless (sb-thread:wait-on-semaphore (car request) :timeout 120)
      (error "The GitHub inbox poller did not respond in time."))
    (destructuring-bind (semaphore failure delivered) request
      (declare (ignore semaphore))
      (when failure (error "~A" failure))
      (format nil "Inbox refreshed from GitHub: ~D new item~:P" delivered))))

(defun finish-inbox-refresh (failure &optional delivered)
  "Resolve any manual refresh with FAILURE or DELIVERED, under *POLLER-LOCK*."
  (when *refresh-request*
    (setf (cdr *refresh-request*) (list failure delivered))
    (sb-thread:signal-semaphore (car *refresh-request*))
    (setf *refresh-request* nil)))

(defun poll-loop ()
  (let ((delay *poll-interval*))
    (loop until *poller-stop*
          do (let* ((events '()) (failure nil))
               (setf delay (handler-case (progn (setf events (poll-once)) *poll-interval*)
                             (error (condition)
                               (setf failure (princ-to-string condition)
                                     *last-error* (list (now) failure))
                               (min *max-backoff* (* 2 delay)))))
               ;; Deliver after failed polls too, so Emacs gets what was saved.
               (let ((delivered (ignore-errors (deliver-pending))))
                 (apply #'mentat-kernel:log-event "github" "poll"
                        :ok (not failure) :events (length events) :next-poll-seconds delay
                        (append (when delivered (list :delivered delivered))
                                (when failure (list :error failure))
                                (when *last-delivery-error*
                                  (list :delivery-error (second *last-delivery-error*)))
                                (when (and (not failure) *truncated*)
                                  (list :truncated (coerce *truncated* 'vector)))))
                 ;; Completing the request and going to sleep take the same
                 ;; lock as posting the request, so its wakeup cannot be lost.
                 (sb-thread:with-mutex (*poller-lock*)
                   (finish-inbox-refresh
                    (cond (failure (format nil "GitHub poll failed: ~A" failure))
                          (*last-delivery-error*
                           (format nil "GitHub inbox delivery failed: ~A" (second *last-delivery-error*)))
                          ((not delivered) "GitHub inbox delivery failed; see the kernel log."))
                    delivered)
                   (unless *poller-stop*
                     (sb-thread:condition-wait *poller-wake* *poller-lock* :timeout delay))))))))

(defun poller-running-p ()
  (and *poller* (sb-thread:thread-alive-p *poller*)))

(defun start-poller (&key (interval *poll-interval*))
  "Start the GitHub inbox poller unless it is running, polling every INTERVAL
seconds.  Return T when this call started it.  Only the kernel init file
calls this."
  (check-type interval (integer 30))
  (setf *poll-interval* interval)
  (sb-thread:with-mutex (*poller-lock*)
    (unless (poller-running-p)
      (setf *poller-stop* nil
            *poller* (sb-thread:make-thread (lambda () (poll-loop)) :name "GitHub inbox poller"))
      t)))

(defun stop-poller ()
  "Stop the poller after its current poll and wait for it.  Return T when it was running."
  (let ((thread (sb-thread:with-mutex (*poller-lock*)
                  (setf *poller-stop* t)
                  (finish-inbox-refresh "The GitHub inbox poller stopped.")
                  (sb-thread:condition-broadcast *poller-wake*)
                  *poller*)))
    (when (and thread (sb-thread:thread-alive-p thread))
      (sb-thread:join-thread thread :default nil :timeout 120)
      t)))

(defun poller-status ()
  "Return the poller's state: running, interval, last_poll, last_error,
truncated searches, the state file and the number of saved events.
Each poller cycle also logs a github poll event to the kernel log with ok,
new events, delivered, errors and the next delay.  Events Emacs did not
accept stay undelivered and are retried on the next poll."
  (let ((state (ignore-errors (read-state))))
    (obj "running" (poller-running-p) "interval" *poll-interval*
         "subscriptions" (let ((*print-case* :downcase)) (prin1-to-string *subscriptions*))
         "last_error" (if *last-error*
                           (obj "at" (first *last-error*) "message" (second *last-error*))
                           'null)
         "last_poll" (or *last-poll* 'null)
         "last_delivery_error" (if *last-delivery-error*
                                    (obj "at" (first *last-delivery-error*)
                                         "message" (second *last-delivery-error*))
                                    'null)
         "undelivered" (count-if-not (lambda (event) (eq t (jget event "delivered")))
                                     (or (jget state "events") #()))
         "truncated" (coerce *truncated* 'vector) "state_file" (uiop:native-namestring (state-file))
         "events" (length (or (jget state "events") #())))))

(defun inbox (&key (limit 20) kinds)
  "Return up to LIMIT saved events, newest first, as a vector of objects.
KINDS, a list of kind strings, keeps only those kinds."
  (let ((events (coerce (or (jget (read-state) "events") #()) 'list)))
    (when kinds
      (setf events (remove-if-not (lambda (event) (member (jget event "kind") kinds :test #'equal))
                                  events)))
    (coerce (subseq events 0 (min limit (length events))) 'vector)))
