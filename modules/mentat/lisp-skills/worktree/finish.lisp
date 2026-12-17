;;;; finish.lisp --- Clean up one approved session or worktree

(in-package #:worktree)

(defun repository-main (directory)
  (when (and (stringp directory) (uiop:directory-exists-p directory)
             (zerop (nth-value 1 (git directory '("rev-parse" "--show-toplevel")
                                      :accept '(0 128)))))
    (record-value (first (worktree-records directory)) "worktree ")))

(defun review-number (text)
  (when (and (plusp (length text)) (every (lambda (c) (find c "0123456789")) text))
    text))

(defparameter +review-prefix+ "refs/mentat/review/")

(defun review-ref-number (ref)
  (when (and ref (str:starts-with-p +review-prefix+ ref))
    (let ((name (subseq ref (length +review-prefix+))))
      (review-number (if (str:ends-with-p "-current" name)
                         (subseq name 0 (- (length name) (length "-current")))
                         name)))))

(defun review-refs (main)
  "Return (REF OID NUMBER) for direct review refs in MAIN."
  (loop for line in (str:lines (git main (list "for-each-ref" "--format=%(refname) %(objectname) %(symref)"
                                              +review-prefix+)))
        for (ref oid symref) = (str:words line)
        for number = (review-ref-number ref)
        when (and number oid (not symref)) collect (list ref oid number)))

(defun origin-pr-repository-p (origin slug)
  (let* ((url (string-right-trim "/" origin))
         (url (if (str:ends-with-p ".git" url) (subseq url 0 (- (length url) 4)) url)))
    (or (str:ends-with-p (concatenate 'string "/" slug) url :ignore-case t)
        (str:ends-with-p (concatenate 'string ":" slug) url :ignore-case t))))

(defun review-claim-number (claim origin)
  (cond ((str:starts-with-p "pr:" claim)
         (review-number (subseq claim 3)))
        ((str:starts-with-p "github-pr:" claim)
         (let ((end (position #\# claim :from-end t)))
           (when (and end (> end 10) (origin-pr-repository-p origin (subseq claim 10 end)))
             (review-number (subseq claim (1+ end))))))))

(defun review-name-number (name)
  "Return N from a review checkout NAME, pr-review-N or review-N."
  (loop for prefix in '("pr-review-" "review-")
        when (and (stringp name) (str:starts-with-p prefix name))
          return (review-number (subseq name (length prefix)))))

(defun review-directory-number (directory)
  "Return the review number from a .worktrees/pr-review-N or .worktrees/review-N path."
  (when directory
    (let ((parts (pathname-directory (uiop:ensure-directory-pathname directory))))
      (when (equal ".worktrees" (car (last (butlast parts))))
        (review-name-number (car (last parts)))))))

(defun item-review-refs (refs origin roots record)
  "Identify the item's refs by claim, review directory, or detached HEAD."
  (let* ((branch (record-value record "branch "))
         (explicit (review-ref-number branch))
         (claims (remove-duplicates
                  (loop for root across roots append
                        (loop for claim across (jget root "claims")
                              for number = (review-claim-number claim origin)
                              when number collect number))
                  :test #'equal))
         (head-matches (and (member "detached" record :test #'equal)
                            (remove-duplicates
                             (loop for (nil oid number) in refs
                                   when (equal oid (record-value record "HEAD ")) collect number)
                             :test #'equal)))
         (number (or explicit
                     (and (not (cdr claims)) (first claims))
                     (and (member "detached" record :test #'equal)
                          (review-directory-number (record-value record "worktree ")))
                     (and (not (cdr head-matches)) (first head-matches)))))
    (remove number refs :key #'third :test-not #'equal)))

(defun worktree-uses-review-p (record refs number)
  (or (equal number (review-ref-number (record-value record "branch ")))
      (member (record-value record "HEAD ") refs :key #'second :test #'equal)
      ;; Review checkouts keep this name even when their HEAD has since moved.
      (equal number (review-name-number
                     (car (last (pathname-directory
                                 (uiop:ensure-directory-pathname (record-value record "worktree ")))))))))

(defun remove-review-refs (main origin refs result)
  "Delete unused REFS that still have the OIDs seen before cleanup."
  (let* ((number (third (first refs)))
         (records (worktree-records main))
         (reason
           (cond
             ((not (equal refs (remove number (review-refs main) :key #'third :test-not #'equal)))
              "refs changed during cleanup")
             ((or (equal number (review-ref-number (record-value (first records) "branch ")))
                  (some (lambda (record) (worktree-uses-review-p record refs number))
                        (if (member "detached" (first records) :test #'equal) records (rest records))))
              "another worktree uses these refs")
             ((some (lambda (session)
                      (some (lambda (claim)
                              (and (equal number (review-claim-number claim origin))
                                   (or (not (str:starts-with-p "pr:" claim))
                                       (let ((repo (repository-main (jget session "directory"))))
                                         (or (null repo) (equal repo main))))))
                            (jget session "claims")))
                    (sessions:claimed-sessions))
              "another session claims this PR")))
         (names (mapcar #'first refs)))
    (unless reason
      (git main '("update-ref" "--no-deref" "--stdin")
           :input (format nil "~{delete ~A ~A~%~}"
                          (loop for (ref oid) in refs append (list ref oid)))))
    (setf (gethash "review_refs_deleted" result) (if reason #() (coerce names 'vector))
          (gethash "review_refs_kept" result) (if reason
                                                  (map 'vector (lambda (ref) (obj "ref" ref "reason" reason)) names)
                                                  #()))
    result))

(defun finish-item (directory main record session-id state remote archive-displayed recovery-number)
  (let* ((origin (and main (str:trim (git main '("config" "--get" "remote.origin.url") :accept '(0 1)))))
         (refs (and main (review-refs main))))
    (multiple-value-bind (result retired-roots)
        (if record
            (clean-item directory remote nil :expected record :session-id session-id
                        :archive-displayed archive-displayed)
            (sessions:kill session-id :report-blockers t))
      (when (plusp (length (jget result "blockers")))
        (error 'blocked-cleanup :reasons (jget result "blockers")))
      (unless (jget result "confirmation_required")
        (let ((selected (if recovery-number
                            (remove recovery-number refs :key #'third :test-not #'equal)
                            (item-review-refs refs origin (or retired-roots (jget state "roots")) record))))
          (when selected
            (handler-case (remove-review-refs main origin selected result)
              (error (condition)
                (error "Item ~A was cleaned, but review ref cleanup failed: ~A Inspect the refs before retrying."
                       (or session-id directory) condition))))))
      result)))

(defun await-finish (target timeout state complete)
  "Wait for session blockers, then call COMPLETE with the fresh cleanup state."
  (loop with deadline = (+ (get-internal-real-time) (* timeout internal-time-units-per-second))
        for snapshot = (funcall state)
        for blockers = (jget snapshot "blockers")
        for remaining = (/ (- deadline (get-internal-real-time)) internal-time-units-per-second)
        do (when (<= remaining 0)
             (error "Timed out waiting to finish ~A.~{~%  ~A~}" target (coerce blockers 'list)))
           (when (zerop (length blockers))
             (handler-case (return (funcall complete snapshot))
               (blocked-cleanup () nil)))
           (sleep (min 2 remaining))))

(defun removed-review (directory)
  "Return the main checkout and review number for a removed review directory."
  (let ((number (and (not (path-exists-p directory)) (review-directory-number directory))))
    (when number
      (let* ((path (uiop:ensure-directory-pathname directory))
             (parent (uiop:pathname-parent-directory-pathname path))
             (candidate (uiop:pathname-parent-directory-pathname parent))
             (main (repository-main (uiop:native-namestring candidate))))
        (when (and main (same-directory-p main candidate))
          (values main number))))))

(defun verify-finished (result directory worktree session-id)
  "Return RESULT, or signal an error naming what cleanup left behind."
  (unless (jget result "confirmation_required")
    (let ((leftovers
            (append (when (and worktree (path-exists-p worktree))
                      (list (format nil "worktree directory ~A remains" worktree)))
                    (when (and session-id
                               (find session-id (sessions:list-sessions :directory directory)
                                     :test #'equal :key (lambda (row) (jget row "session_id"))))
                      (list (format nil "session ~A is still registered" session-id))))))
      (when leftovers
        (error "Cleanup of ~A did not finish:~{~%  ~A~}" (or session-id worktree) leftovers))))
  result)

(defun finish (target &key (remote :check) (timeout 300) wait)
  "Clean one approved registered session ID or .worktrees directory TARGET.
For a worktree, remove it as CLEAN does, with its sessions and their
non-durable descendants.  For a session outside a worktree, remove that
session and its non-durable descendants without cleaning other worktrees.
An unregistered session ID is an error.  REMOTE is as in CLEAN.

Return the cleanup result, or a detached kernel job ID when busy sessions,
unsent prompts or displayed sessions block cleanup.  The job waits up to
TIMEOUT seconds and stops if the branch or HEAD changes meanwhile.  An idle
displayed review checkout stays readable without Pi instead of blocking.

For a review checkout, also delete the matching refs/mentat/review/N and
N-current unless another worktree uses them or another session claims the
PR; the result lists review_refs_deleted and review_refs_kept.  When an
earlier cleanup removed .worktrees/pr-review-N but left its session, pass
the session ID to remove it and check the refs.  FINISH never forces
cleanup, interrupts work, or changes windows.

WAIT true blocks up to TIMEOUT seconds instead of returning a job ID,
then checks that the worktree directory is gone and SESSION-ID is no
longer registered.  It signals an error naming the remaining blockers or
leftovers, so pass it whenever you report cleanup as done; give the
lisp call a timeout above TIMEOUT.  A confirmation_required result is
returned unverified, since nothing was removed."
  (check-type target (or string pathname))
  (check-type remote (member :check :keep :delete))
  (check-type timeout (integer 1 *))
  (let* ((path-p (or (pathnamep target) (find #\/ target) (uiop:directory-exists-p target)))
         (session-id (unless path-p target))
         (initial (when session-id (sessions:cleanup-state :session-id session-id)))
         (directory (if path-p (uiop:native-namestring (uiop:ensure-directory-pathname target))
                        (jget initial "roots" 0 "directory"))))
    (multiple-value-bind (worktree main record)
        (when (or path-p (child-worktree-p directory)) (cleanup-target directory))
      (when (and worktree (not (uiop:subpathp (pathname worktree)
                                              (uiop:subpathname (uiop:ensure-directory-pathname main) ".worktrees/"))))
        (error "Worktree is not under its main checkout's .worktrees directory: ~A" worktree))
      (multiple-value-bind (recovery-main recovery-number)
          (unless worktree (removed-review directory))
        (setf main (or main (repository-main directory) recovery-main))
        (let* ((origin (and worktree (str:trim (git main '("config" "--get" "remote.origin.url") :accept '(0 1)))))
               (archive-displayed
                 (not (null (and worktree (member "detached" record :test #'equal)
                                 (item-review-refs (review-refs main) origin
                                                   (if session-id (jget initial "roots") #()) record))))))
          (labels ((state ()
                     (if worktree
                         (sessions:cleanup-state :directory worktree :archive-displayed archive-displayed)
                         (sessions:cleanup-state :session-id session-id)))
                   (complete (snapshot)
                     (when (and session-id
                                (if worktree
                                    (not (find session-id (jget snapshot "roots") :test #'equal
                                               :key (lambda (root) (jget root "session_id"))))
                                    (not (equal directory (jget snapshot "roots" 0 "directory")))))
                       (error "Session moved before cleanup: ~A" session-id))
                     (when (and recovery-number (path-exists-p directory))
                       (error "Review checkout reappeared before cleanup: ~A" directory))
                     (finish-item (or worktree directory) main record session-id snapshot remote
                                  archive-displayed recovery-number))
                   (queue-cleanup ()
                     (if wait
                         (await-finish target timeout #'state #'complete)
                         (mentat-kernel:start-job
                      (format nil "Finish ~A" (or session-id worktree))
                      (lambda () (await-finish target timeout #'state #'complete))
                      :detached t :directory (or main (mentat-kernel:session-directory))))))
            (let* ((snapshot (if worktree (state) initial))
                   (result (if (plusp (length (jget snapshot "blockers")))
                               (queue-cleanup)
                               (handler-case (complete snapshot)
                                 (blocked-cleanup () (queue-cleanup))))))
              (if wait
                  (verify-finished result directory worktree session-id)
                  result))))))))
