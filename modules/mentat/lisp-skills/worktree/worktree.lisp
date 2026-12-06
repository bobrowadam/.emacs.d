;;;; worktree.lisp --- Create and clean linked Git worktrees

;;; The same lifecycle as bob-worktrees.el, which Emacs's interactive
;;; commands keep using.  Git and setup run in the kernel; Emacs is asked
;;; only about its project list, unsaved buffers and Mentat sessions.

(defpackage #:worktree
  (:use #:cl)
  (:import-from #:mentat-kernel #:run-command)
  (:import-from #:mentat-http #:obj #:jget)
  (:export #:create #:create-review #:finish #:clean #:clean-children #:clean-when-ready #:start-job #:jobs #:*setup-functions*)
  (:documentation
   "Create Git worktrees under the main checkout's .worktrees directory and
clean them up without losing commits.

  (worktree:create repo \"BRA-1-fix-login\")           new branch from origin/main
  (worktree:create-review repo 2191)                  detached PR head in pr-review-2191
  (worktree:finish session-id-or-dir)                clean up one approved item
  (worktree:finish dir :remote :delete)              also delete origin's branch after approval
  (worktree:clean-when-ready dir :remote :keep)       wait in a background job
  (worktree:clean-children parent-id :check)          sub-sessions and their worktrees
  (worktree:clean-children parent-id :check :session-ids '(\"exact-id\"))
  (worktree:jobs)                                     background setup and logs

CREATE never reuses or overwrites a path or branch.  It adds the worktree
to Emacs's projects and runs *SETUP-FUNCTIONS* in the background; report
their logs, not that setup finished.  A failure after the worktree exists
says so: inspect it, never recreate it.

CREATE-REVIEW fetches origin's refs/pull/N/head into refs/mentat/review/N
and checks it out detached at .worktrees/pr-review-N.  It returns the
directory and full SHA.  It refuses an existing path rather than reusing
it, and runs no setup unless :SETUP is given, since reviews rarely need
installs.  FINISH removes the checkout and its review refs.

Use FINISH after Bob approves cleanup of one item. Pass a registered
session ID or a linked worktree directory under .worktrees. FINISH removes
worktree sessions and their non-durable descendants, preserving Pi history.
Outside a worktree it removes the target session and non-durable descendants
without cleaning other worktrees. It cannot act on an unregistered ID.

FINISH leaves an idle displayed review readable without Pi when it can
identify the detached review checkout. Busy sessions, unsent prompts, and
displayed sessions it cannot preserve make FINISH return a detached job ID.
The job waits up to :TIMEOUT seconds (default 300). Inspect it with
(JOB-RESULT id). FINISH never interrupts sessions, changes windows, or
forces Git cleanup. Use :REMOTE :CHECK unless Bob confirmed :KEEP or :DELETE.

FINISH checks the matching refs/mentat/review/N and N-current after cleanup.
It retains refs used by another worktree or claimed by another session.
Results report review_refs_deleted and review_refs_kept. If an earlier
cleanup removed .worktrees/pr-review-N but left a registered review session,
run FINISH with the session ID to remove the session and check the refs.
Hide that session's buffer first, or let the job wait until you leave it.

CLEAN retires the worktree's Mentat sessions before Git removes the checkout.
It preserves Pi history and removes the local branch after checkout removal.  With :REMOTE :CHECK, the default, it
changes nothing and returns confirmation_required when the branch still
exists on origin: ask Bob, then call again with :DELETE or :KEEP.  It refuses
the main checkout, dirty worktrees, unsaved buffers, displayed or busy
sessions, and branches whose commits are neither contained in the local default branch,
the main checkout's branch or a remote branch nor squash-merged into origin's default branch.  :FORCE T discards uncommitted
and untracked changes, only when Bob explicitly authorizes it; the commit
checks still apply.  When a worktree's only changes are untracked symbolic
links into the main checkout, as setup creates, CLEAN removes them first.  A failed cleanup may have changed state: inspect the
worktree, branches and sessions before retrying.

CLEAN-CHILDREN cleans up after an orchestrator, PARENT-ID usually being
(mentat-kernel:session-id).  It CLEANs each worktree under .worktrees that
its non-durable sub-sessions use, and kills the sub-sessions elsewhere.  A
worktree that CLEAN refuses or that needs remote confirmation keeps its
sessions; the result says why.  Durable sub-sessions are kept.  Run it only
when Bob asks to clean up the sub-sessions. For finished-only cleanup, pass
:SESSION-IDS with the exact IDs of the approved direct children. An explicit
empty list or vector does nothing. Selective cleanup keeps a worktree if
its removal would affect another session, and refuses a session kill if the
ordinary cascade would kill any unselected descendants. Pi transcripts are
preserved as in unfiltered cleanup. Omit :SESSION-IDS only when
Bob authorizes the usual unfiltered cleanup.

CLEAN-WHEN-READY queues a detached kernel job, even from a session in DIR.
It waits until the target sessions are idle and not displayed.  Ask Bob to
leave their buffers if needed; never change his windows.  The job does not
send a notice; use (JOB-RESULT id) or (CANCEL-JOB id) from any kernel session.
It stops after :TIMEOUT seconds (default 300) if still blocked.  It uses CLEAN
without :FORCE and never deletes a remote branch; use :REMOTE :KEEP only after
Bob confirms.  If the branch or HEAD changes while waiting, it stops."))

(in-package #:worktree)

;;; Git

(defun git (directory arguments &key (accept '(0)) input environment)
  "Run git with ARGUMENTS in DIRECTORY.  Return its output and exit status.
Signal an error unless the status is in ACCEPT."
  (multiple-value-bind (output errors status)
      (run-command (append (and environment (list* "env" environment))
                           (list* "git" "-C" (uiop:native-namestring directory) arguments))
                   :input input)
    (unless (member status accept)
      (error "git ~A failed (~A): ~A" (first arguments) status
             (str:trim (str:concat errors output))))
    (values output status)))

(defun worktree-records (directory)
  "Return DIRECTORY's repository worktrees as lists of porcelain fields.
The first record is the main checkout."
  (let ((records '()) (record '()))
    (dolist (field (uiop:split-string (git directory '("worktree" "list" "--porcelain" "-z"))
                                      :separator (string (code-char 0))))
      (if (string= field "")
          (when record (push (nreverse record) records) (setf record '()))
          (push field record)))
    (when record (push (nreverse record) records))
    (nreverse records)))

(defun record-value (record prefix)
  (let ((field (find-if (lambda (field) (str:starts-with-p prefix field)) record)))
    (and field (subseq field (length prefix)))))

(defun same-directory-p (a b)
  (let ((a (probe-file a)) (b (probe-file b)))
    (and a b (equal (uiop:native-namestring a) (uiop:native-namestring b)))))

(defun path-exists-p (path)
  "True when PATH exists, even as a broken symbolic link."
  (and (ignore-errors (sb-posix:lstat (string-right-trim "/" path))) t))

;;; Background setup

(defvar *jobs* '() "Background setup jobs, most recent first.")
(defvar *jobs-lock* (sb-thread:make-mutex :name "worktree jobs"))

(defun start-job (name command directory)
  "Run COMMAND in DIRECTORY in the background, logging its output.
Return a JSON object with the job's name and log file."
  (let* ((log (uiop:xdg-cache-home "mentat" "jobs"
                                   (format nil "~A-~D.log" name (get-universal-time))))
         (process (progn (ensure-directories-exist log)
                         (uiop:launch-program command :directory directory
                                                      :output log :if-output-exists :supersede
                                                      :error-output :output :input nil))))
    (sb-thread:with-mutex (*jobs-lock*)
      (push (list name (uiop:native-namestring log) process) *jobs*))
    (obj "name" name "log" (uiop:native-namestring log))))

(defun jobs ()
  "Return background setup jobs with their status: running or the exit code."
  (map 'vector (lambda (job)
                 (destructuring-bind (name log process) job
                   (obj "name" name "log" log
                        "status" (if (uiop:process-alive-p process)
                                     "running"
                                     (uiop:wait-process process)))))
       (sb-thread:with-mutex (*jobs-lock*) (copy-list *jobs*))))

(defun update-graphify (directory)
  "Update an existing Graphify graph for DIRECTORY, when the tool is installed."
  (when (ignore-errors (zerop (nth-value 2 (run-command '("sh" "-c" "command -v graphify-worktree-update")))))
    (start-job "graphify-worktree-update"
               (list "graphify-worktree-update" (uiop:native-namestring directory))
               directory)))

(defvar *setup-functions* '(update-graphify)
  "Functions called with a new worktree's directory.
Each returns a job from START-JOB, or NIL.  CREATE does not wait for them.")

;;; Creation

(defun create (repository branch &key (start-point "origin/main") (setup *setup-functions*))
  "Create BRANCH from START-POINT in a new worktree of REPOSITORY.
Place it under the main checkout's .worktrees directory, replacing slashes
in BRANCH with dashes for the directory only.  Call SETUP functions with the
new directory.  Return its directory, branch and setup jobs."
  (dolist (value (list branch start-point))
    (unless (and (str:non-blank-string-p value) (not (str:starts-with-p "-" value)))
      (error "Branch and starting revision must be explicit names, not ~S." value)))
  (unless (uiop:directory-exists-p repository)
    (error "Worktree source must be an existing directory, not ~S." repository))
  (git repository (list "check-ref-format" "--branch" branch))
  (let* ((main (first (worktree-records repository)))
         (root (record-value main "worktree ")))
    (when (or (null root) (member "bare" main :test #'string=))
      (error "Worktree creation requires a non-bare main checkout."))
    (let ((target (format nil "~A/.worktrees/~A/" root (substitute #\- #\/ branch))))
      (when (path-exists-p target)
        (error "Worktree destination already exists: ~A" target))
      (git repository (list "worktree" "add" "-b" branch "--" (string-right-trim "/" target) start-point)
           :environment '("LEFTHOOK=0"))
      (handler-case
          (progn
            (mentat-emacs:remember-project target)
            (obj "directory" target "branch" branch
                 "setup" (coerce (remove nil (mapcar (lambda (function) (funcall function target)) setup))
                                 'vector)))
        (error (condition)
          (error "Worktree created at ~A, but setup failed: ~A Do not recreate it." target condition))))))

(defun create-review (repository number &key setup)
  "Check out pull request NUMBER of REPOSITORY's origin for review.
Fetch its head into refs/mentat/review/NUMBER and add a detached worktree at
.worktrees/pr-review-NUMBER under the main checkout.  Refuse an existing
path.  Call SETUP functions, none by default, with the new directory.
Return its directory, full SHA, ref and setup jobs."
  (check-type number (integer 1 *))
  (unless (uiop:directory-exists-p repository)
    (error "Worktree source must be an existing directory, not ~S." repository))
  (let* ((main (first (worktree-records repository)))
         (root (record-value main "worktree "))
         (ref (format nil "refs/mentat/review/~D" number))
         (target (format nil "~A/.worktrees/pr-review-~D/" root number)))
    (when (or (null root) (member "bare" main :test #'string=))
      (error "Worktree creation requires a non-bare main checkout."))
    (when (path-exists-p target)
      (error "Review worktree already exists: ~A Use it or FINISH it; it was not changed." target))
    (git root (list "fetch" "-q" "origin" (format nil "+refs/pull/~D/head:~A" number ref)))
    (git root (list "worktree" "add" "-q" "--detach" "--" (string-right-trim "/" target) ref)
         :environment '("LEFTHOOK=0"))
    (handler-case
        (progn
          (mentat-emacs:remember-project target)
          (obj "directory" target
               "sha" (str:trim (git target '("rev-parse" "HEAD")))
               "ref" ref
               "setup" (coerce (remove nil (mapcar (lambda (function) (funcall function target)) setup))
                               'vector)))
      (error (condition)
        (error "Review worktree created at ~A, but setup failed: ~A Do not recreate it." target condition)))))

;;; Cleanup

(define-condition blocked-cleanup (error)
  ((reasons :initarg :reasons :reader cleanup-blockers))
  (:report (lambda (condition stream)
             (format stream "Worktree sessions cannot close: ~{~A~^; ~}."
                     (coerce (cleanup-blockers condition) 'list)))))

(defun check-closable (directory archive-displayed)
  "Refuse cleanup while DIRECTORY has unsaved buffers or blocked sessions."
  (let ((buffers (mentat-emacs:unsaved-buffers directory))
        (blockers (if archive-displayed
                      (jget (sessions:cleanup-state :directory directory :archive-displayed t) "blockers")
                      (sessions:directory-blockers directory))))
    (when (plusp (length buffers))
      (error "Worktree has unsaved buffers: ~{~A~^, ~}." (coerce buffers 'list)))
    (when (plusp (length blockers))
      (error 'blocked-cleanup :reasons blockers))))

(defun squash-merged-p (main branch)
  "True when origin's default branch has a commit with BRANCH's whole patch."
  (let* ((ref (concatenate 'string "refs/heads/" branch))
         (base (str:trim (git main (list "merge-base" "refs/remotes/origin/HEAD" ref))))
         (patch (first (str:words (git main '("patch-id" "--stable")
                                       :input (git main (list "diff" base ref)))))))
    (and patch
         (some (lambda (line) (equal patch (first (str:words line))))
               (str:lines (git main '("patch-id" "--stable")
                               :input (git main (list "log" "--no-merges" "--pretty=medium" "-p"
                                                      (format nil "~A..refs/remotes/origin/HEAD" base)))))))))

(defun preserved-p (main branch delete-remote)
  "True when deleting BRANCH loses no commits.
Accept the local default branch, the branch checked out in MAIN, or a
remaining remote branch that contains it, or a remote default branch that
already has its changes."
  (let* ((ref (concatenate 'string "refs/heads/" branch))
         (remote-default (str:trim (git main '("symbolic-ref" "--quiet" "refs/remotes/origin/HEAD")
                                        :accept '(0 1))))
         (local-default (concatenate 'string "refs/heads/"
                                     (if (str:starts-with-p "refs/remotes/origin/" remote-default)
                                         (subseq remote-default (length "refs/remotes/origin/"))
                                         "main")))
         (main-line (str:trim (git main '("symbolic-ref" "--quiet" "HEAD") :accept '(0 1)))))
    (or (some (lambda (line)
                (and (plusp (length line))
                     (not (equal ref line))
                     (zerop (nth-value 1 (git main (list "show-ref" "--verify" "--quiet" line)
                                              :accept '(0 1))))
                     (zerop (nth-value 1 (git main (list "merge-base" "--is-ancestor" ref line)
                                              :accept '(0 1))))))
              (list local-default main-line))
        (remove-if (lambda (remote)
                     (and delete-remote (string= remote (concatenate 'string "refs/remotes/origin/" branch))))
                   (str:lines (git main (list "for-each-ref" "--format=%(refname)" "--contains" ref "refs/remotes/"))))
        (multiple-value-bind (output status)
            (git main (list "merge-tree" "--write-tree" "refs/remotes/origin/HEAD" ref) :accept '(0 1))
          (and (zerop status)
               (equal (first (str:lines output))
                      (str:trim (git main '("rev-parse" "refs/remotes/origin/HEAD^{tree}"))))))
        (squash-merged-p main branch))))

(defun cleanup-target (directory)
  "Return the canonical target, main checkout and Git record for DIRECTORY."
  (unless (and (stringp directory) (uiop:directory-exists-p directory))
    (error "Worktree must be an existing directory, not ~S." directory))
  (let* ((target (uiop:native-namestring (truename (uiop:ensure-directory-pathname directory))))
         (records (worktree-records target))
         (main (record-value (first records) "worktree "))
         (record (find-if (lambda (record) (same-directory-p (record-value record "worktree ") target))
                          records)))
    (unless record (error "Not a registered Git worktree: ~A" target))
    (when (same-directory-p main target) (error "Cannot clean the main checkout: ~A" target))
    (values target main record)))

(defun remove-setup-links (target main)
  "Remove untracked symbolic links in TARGET that point into checkout MAIN.
Setup links shared files from the main checkout; they are not work.  Act only
when such links are TARGET's only changes, and remove the directories they
leave empty.  Never follow or delete a link's target."
  (let* ((main (truename (uiop:ensure-directory-pathname main)))
         (shared (uiop:subpathname main ".worktrees/"))
         (entries (remove "" (uiop:split-string
                                (git target '("status" "--porcelain" "-z" "--untracked-files=all"))
                                :separator (string (code-char 0)))
                          :test #'string=))
         (links (mapcar (lambda (entry) (concatenate 'string target (subseq entry 3))) entries)))
    (when (and links
               (every (lambda (entry link)
                        (and (str:starts-with-p "?? " entry)
                             (sb-posix:s-islnk (sb-posix:stat-mode (sb-posix:lstat link)))
                             (let ((resolved (probe-file link)))
                               (and resolved
                                    (uiop:subpathp resolved main)
                                    (not (uiop:subpathp resolved shared))))))
                      entries links))
      (dolist (link links)
        (sb-posix:unlink link)
        (loop for directory = (uiop:pathname-directory-pathname link)
                then (uiop:pathname-parent-directory-pathname directory)
              while (and (uiop:subpathp directory (pathname target))
                         (not (uiop:pathname-equal directory (pathname target)))
                         (ignore-errors (sb-posix:rmdir (uiop:native-namestring directory)) t)))))))

(defun scoped-session-request (operation scope &rest fields)
  "Use the private Emacs cleanup adapter to enforce SCOPE at retirement."
  (destructuring-bind (parent-id session-ids) scope
    (sessions::request (list* :operation operation :parent_id parent-id
                             :session_ids (coerce session-ids 'vector) fields))))

(defun clean-item (directory remote force &key expected archive-displayed session-id scope)
  "Check Git preservation, then retire sessions and remove DIRECTORY."
  (unless (member remote '(:check :delete :keep))
    (error "REMOTE must be :CHECK, :DELETE or :KEEP, not ~S." remote))
  (multiple-value-bind (target main record) (cleanup-target directory)
    (when (and expected (not (equal expected record)))
      (error "Worktree changed before cleanup: ~A" target))
    (when scope
      (scoped-session-request "check-scoped-worktree" scope :directory target))
    (check-closable target archive-displayed)
    (let* ((branch (record-value record "branch refs/heads/"))
           (remote-exists
             (and branch
                  (zerop (nth-value 1 (git main '("config" "--get" "remote.origin.url") :accept '(0 1))))
                  (zerop (nth-value 1 (git main (list "ls-remote" "--exit-code" "--heads" "origin"
                                                      (concatenate 'string "refs/heads/" branch))
                                           :accept '(0 2))))))
           (delete-remote (and remote-exists (eq remote :delete))))
      (when (and remote-exists (eq remote :check))
        (return-from clean-item
          (obj "directory" target "branch" branch "remote_branch_existed" t
               "confirmation_required" t)))
      (when (and branch (not (preserved-p main branch delete-remote)))
        (error "Branch ~A has commits that no default or remaining remote branch preserves; ~
push or merge it first." branch))
      (unless branch
        (let ((head (record-value record "HEAD ")))
          (unless (plusp (length (git main (list "for-each-ref" "--count=1"
                                                (concatenate 'string "--contains=" head)
                                                "refs/heads/" "refs/remotes/" "refs/tags/"
                                                "refs/mentat/review/"))))
            (error "Detached HEAD ~A is not preserved; create a branch or push it first." head))))
      (remove-setup-links target main)
      (let* ((retired (if scope
                          (scoped-session-request "remove-scoped-worktree" scope
                                                  :directory target :main main
                                                  :expected (coerce record 'vector))
                          (sessions:remove-worktree target main record :force force
                                                    :archive-displayed archive-displayed :session-id session-id)))
             (blockers (jget retired "blockers")))
        (when (plusp (length blockers))
          (error 'blocked-cleanup :reasons blockers))
        (handler-case
            (progn
              (mentat-emacs:forget-projects-under target)
              (when branch (git main (list "branch" "-D" "--" branch)))
              (when delete-remote
                (git main (list "push" "origin" "--delete" (concatenate 'string "refs/heads/" branch))))
              (values (obj "directory" target "branch" branch
                           "remote_branch_existed" (and remote-exists t)
                           "remote_branch_deleted" delete-remote
                           "sessions_closed" (jget retired "sessions_closed"))
                      (jget retired "roots")))
          (error (condition)
            (error "Worktree ~A was removed, but cleanup failed: ~A Inspect the branches and sessions before retrying."
                   target condition)))))))

(defun clean (directory &key (remote :check) force)
  "Remove worktree DIRECTORY, its local branch and its Mentat sessions.
REMOTE is :CHECK, :DELETE or :KEEP for a branch that still exists on origin.
FORCE discards uncommitted and untracked changes."
  (values (clean-item directory remote force)))

(defun child-worktree-p (directory)
  "True when DIRECTORY is a linked worktree under its main checkout's .worktrees."
  (multiple-value-bind (target main)
      (ignore-errors (cleanup-target directory))
    (and target
         (uiop:subpathp (pathname target)
                        (uiop:subpathname (uiop:ensure-directory-pathname main) ".worktrees/")))))

(defun clean-children (parent-id remote &key (session-ids nil selective))
  "Kill non-durable sub-sessions of PARENT-ID and remove their worktrees.
REMOTE is :CHECK, :DELETE or :KEEP, as for CLEAN. If supplied, SESSION-IDS
is a list or vector of exact direct-child IDs; empty means no cleanup.
Refuse a selective operation whose ordinary cleanup would also remove an
unselected session. Return removed worktrees, killed session IDs, directories
needing remote confirmation, and what was kept with the reason."
  (check-type parent-id string)
  (check-type remote (member :check :delete :keep))
  (when selective
    (unless (and (or (and (vectorp session-ids) (not (stringp session-ids)))
                     (and (listp session-ids) (list-length session-ids)))
                 (every #'stringp session-ids))
      (error "SESSION-IDS must be a list or vector of exact direct-child IDs.")))
  (let ((children (unless (and selective (zerop (length session-ids)))
                    (coerce (sessions:list-children parent-id) 'list)))
        (directories '()) removed killed confirm kept)
    (when selective
      (dolist (id (coerce session-ids 'list))
        (unless (find id children :test #'equal :key (lambda (child) (jget child "session_id")))
          (error "Session ~S is not a direct child of ~S." id parent-id)))
      (setf children (remove-if-not (lambda (child)
                                     (find (jget child "session_id") session-ids :test #'equal))
                                   children)))
    (dolist (child children)
      (pushnew (jget child "directory") directories :test #'equal))
    (dolist (directory (nreverse directories))
      (let* ((here (remove directory children :test-not #'equal
                                              :key (lambda (child) (jget child "directory"))))
             (durable (remove-if-not (lambda (child) (eq t (jget child "durable"))) here))
             (worktree (child-worktree-p directory)))
        (dolist (child durable)
          (push (obj "session_id" (jget child "session_id") "reason" "durable") kept))
        (flet ((keep (condition)
                 (push (obj "directory" directory "reason" (princ-to-string condition)) kept)))
          (cond ((and worktree (null durable))
                 (handler-case
                     (let ((result (if selective
                                       (clean-item directory remote nil
                                                   :scope (list parent-id (mapcar (lambda (child)
                                                                                    (jget child "session_id"))
                                                                                  here)))
                                       (clean directory :remote remote))))
                       (if (jget result "confirmation_required")
                           (push directory confirm)
                           (progn (push result removed)
                                  (setf killed (append killed (coerce (jget result "sessions_closed") 'list))))))
                   (error (condition) (keep condition))))
                (t
                 (when worktree
                   (keep "A durable sub-session uses this worktree."))
                 (unless (and selective worktree)
                   (dolist (child (set-difference here durable))
                     (handler-case
                         (let* ((id (jget child "session_id"))
                                (result (if selective
                                            (scoped-session-request "kill-scoped-child" (list parent-id (list id))
                                                                    :session_id id)
                                            (sessions:kill id))))
                           (setf killed (append killed (coerce (jget result "killed_session_ids") 'list))))
                       (error (condition) (keep condition))))))))))
    (obj "worktrees_removed" (coerce (nreverse removed) 'vector)
         "sessions_killed" (coerce killed 'vector)
         "confirmation_required" (coerce (nreverse confirm) 'vector)
         "kept" (coerce (nreverse kept) 'vector))))

(defun clean-when-ready (directory &key (remote :check) (timeout 300))
  "Return a detached kernel job ID for CLEAN once DIRECTORY's sessions can close.
Wait up to TIMEOUT seconds for session blockers. Use JOB-RESULT to inspect
its result. REMOTE is :CHECK or :KEEP; never force cleanup."
  (check-type remote (member :check :keep))
  (check-type timeout (integer 1 *))
  (multiple-value-bind (target main record) (cleanup-target directory)
    (mentat-kernel:start-job
     (format nil "Clean worktree ~A" (car (last (pathname-directory (pathname target)))))
     (lambda ()
       (loop with deadline = (+ (get-internal-real-time) (* timeout internal-time-units-per-second))
             for blockers = (sessions:directory-blockers target)
             for remaining = (/ (- deadline (get-internal-real-time)) internal-time-units-per-second)
             when (<= remaining 0)
               do (error "Timed out waiting to clean ~A.~{~%  ~A~}" target (coerce blockers 'list))
             when (zerop (length blockers))
               do (unless (equal record (nth-value 2 (cleanup-target target)))
                    (error "Worktree changed while cleanup was waiting; inspect ~A before retrying." target))
                  (handler-case (return (clean-item target remote nil :expected record))
                    (blocked-cleanup () nil))
             do (sleep (min 2 remaining))))
     :detached t :directory main)))
