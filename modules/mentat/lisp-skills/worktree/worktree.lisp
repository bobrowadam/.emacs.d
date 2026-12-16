;;;; worktree.lisp --- Create and clean linked Git worktrees

;;; The same lifecycle as bob-worktrees.el, which Emacs's interactive
;;; commands keep using.  Git and setup run in the kernel; Emacs is asked
;;; only about its project list, unsaved buffers and Mentat sessions.

(defpackage #:worktree
  (:use #:cl)
  (:import-from #:mentat-kernel #:run-command)
  (:import-from #:mentat-http #:obj #:jget)
  (:export #:create #:create-review #:finish #:clean #:clean-children #:*setup-functions* #:start-job)
  (:documentation
   "Create Git worktrees under the main checkout's .worktrees directory and
clean them up without losing commits.

  (worktree:create repo \"BRA-1-fix-login\")           from the main checkout's local branch
  (worktree:create-review repo 2191)                  detached PR head in pr-review-2191
  (worktree:finish session-id-or-dir)                clean up one approved item
  (worktree:finish dir :remote :delete)              also delete origin's branch after approval
  (worktree:clean-children parent-id :check)          sub-sessions and their worktrees
  (worktree:clean-children parent-id :check :session-ids '(\"exact-id\"))

CREATE never reuses or overwrites a path or branch.  It adds the worktree
to Emacs's projects and starts *SETUP-FUNCTIONS* in the background; report
their log files, not that setup finished.  A failure after the worktree
exists says so: inspect it, never recreate it.

Before working in a handed-off topic worktree, check the intended merge
base with git rev-list --left-right --count main...HEAD (substitute the
actual target).  The first count is target-only commits.  If unexpectedly
large, inspect the base before cherry-picking: origin/main can lag local
main even when git status shows a current upstream.  After an approved
rebase, use git diff --name-only main...HEAD to distinguish topic changes
from files brought in by the rebase when triaging changed-file checks.

To move uncommitted work onto a teammate's PR branch, commit it as a
temporary WIP commit with --no-verify, git rebase origin/BRANCH, resolve
any conflicts and git rebase --continue, then git reset BRANCH-HEAD-SHA
so the work is uncommitted again on top of their commit.  Run the rebase
as its own command and read its status: piping it into tail under set -e
reports tail's status, so a following reset runs inside the stopped
rebase.  If that happened, rebase --abort can fail on untracked files;
resolve the conflict markers, then git rebase --quit and git reset
BRANCH-HEAD-SHA, and grep for leftover markers.

To carry part of a closed or superseded branch into a new one, run git
switch -c NEW origin/main, then git checkout OLD-SHA -- PATHS.  That
stages the files, so git add any later edits before committing and
check git status is clean afterwards: commit takes only the index while
tests ran on the working tree, and a leftover unstaged edit blocks the
later rebase.  Hunks that a merged sibling PR also added drop out when
the new branch is rebased onto main.

To explain deployed behavior from a topic worktree, fetch and read the
code with git show origin/main:PATH, not the worktree's files: the
worktree is a snapshot from its creation, and fixes may have landed
since.  Check that a recent fix is present with git merge-base
--is-ancestor SHA HEAD, and confirm a commit message's claim, such as a
raised timeout, against the constant on origin/main before citing it.

When Bob approves merging a Mentat topic but the current session must
keep its worktree, verify the tree is clean and HEAD is the tested commit.
Create an unchecked-out local branch with git branch UNIQUE-NAME HEAD,
then run (mentat-checks:merge \"UNIQUE-NAME\").  Cleanup targets the merged
branch, so the original branch, worktree and session remain.  Report that
explicitly; this is not a substitute for requested cleanup.

A Mentat worktree created from another project's session merges only from
a session in the Mentat checkout, because MENTAT-CHECKS:MERGE uses the
calling session's directory.  Once Bob approves the merge, start a
sub-session there with (sessions:create MENTAT-DIR :parent
(mentat-kernel:session-id) :reply t :handoff ...) whose only task is the
merge, and report its reply.  When MERGE returns :STATUS :INCOMPLETE
at :PHASE :CLEANUP, the merge landed but the worktree stayed: check it
is clean, then remove it with (worktree:finish DIR), not raw git
worktree remove --force, which skips its session and commit checks.

CREATE-REVIEW checks out a PR head detached at .worktrees/pr-review-N and
returns the directory and full SHA.  It runs no setup unless :SETUP is
given, since reviews rarely need installs.  For a detached checkout of an
unpushed commit, such as reviewing your own branch before its PR exists,
run git worktree add --detach with the absolute path
MAIN-CHECKOUT/.worktrees/review-NAME: a relative .worktrees path from a
linked worktree nests the new one inside it.

For old worktrees see references/triage.md. For rebase trials read
references/rehearsal.md, for selective ports references/recovery.md,
and for merged branch cleanup references/sweep.md.

Cleanup rules, for every cleanup function:
- Clean only items Bob approved.  Pass :REMOTE :CHECK, the default, unless
  Bob confirmed :KEEP or :DELETE for the branch on origin; on
  confirmation_required, ask him, then call again.  A job FINISH returns
  for the calling session's own worktree can end at confirmation_required
  after the turn, having removed nothing, so report it as pending, never
  as done, and read (JOB-RESULT id) before saying it ran.  When offering cleanup
  of a pushed branch, ask about origin's branch in the same question, so
  his approval covers :REMOTE and needs no second round.  Before offering,
  run git worktree list and git branch -a for every worktree in the
  offer: each worktree's own branch may be on origin, not only the branch
  a session named, and a worktree may sit nested in another worktree's
  .worktrees, at a path FINISH must be given exactly.  Finish a nested
  worktree before the one that contains it.
- Offer only cleanup candidates.  Leave work with an open PR, an
  unfinished issue or a live task session out of cleanup questions
  entirely, not even as an exclusion or inside a delete-all choice: naming it
  reads as a proposal to delete active work.  Report it as kept instead.
  A merged PR does not make its worktree a candidate: read the task
  issue named by the worktree directory and session, which can differ
  from the checked-out branch, since a merged PR may be only a
  prerequisite step of a still-open task.
- Never force.  Only CLEAN takes :FORCE T, which discards uncommitted and
  untracked changes; use it only when Bob explicitly authorizes it.
  Before asking, classify the dirt with git status --porcelain and
  git log origin/main..HEAD: a worktree with no commits ahead and only
  deleted tracked files is an interrupted removal, not unfinished work,
  so say that when asking for :FORCE T.
- Never interrupt sessions or change Bob's windows.  Cleanup refuses the
  main checkout, unsaved buffers, busy or displayed sessions, and branches
  whose commits nothing else preserves.  Ask Bob to leave a buffer if needed.
- When Bob approves dropping a branch whose unmerged commits are superseded,
  no cleanup function will do it, by design.  First confirm no session is
  registered in the worktree, then record each branch's short SHA, run
  git worktree remove PATH (with --force only when its dirt is also
  approved) and git branch -D BRANCH, and report the SHAs so the reflog
  can recover them.
- Cleanup preserves Pi history, not registration.  When Bob wants to keep
  a session but remove its worktree, move it first with
  (sessions:change-directory id main-dir).  Verify the ID appears in
  (sessions:list-sessions :directory main-dir) and no longer under the
  old directory before cleaning it: a queued move is not complete.
- A failed cleanup may have changed state:
  inspect the worktree, branches and sessions before retrying.

Use FINISH for one approved session ID or .worktrees directory.  When
sessions block it, FINISH returns a detached job ID that waits up to
:TIMEOUT seconds; inspect it with (JOB-RESULT id) or stop it with
(CANCEL-JOB id) from any kernel session, including one inside the worktree.
A kernel restart drops these jobs, so check that an approved cleanup's
.worktrees directory is gone before reporting it done; if not, call FINISH
again, with the directory when its session is no longer registered.
A review checkout re-reviewed at a newer PR head sits detached on a
commit that refs/mentat/review/N does not hold, so FINISH refuses it as
not preserved.  When the worktree is clean and HEAD equals the PR's head
on GitHub, run git update-ref refs/mentat/review/N HEAD-SHA, then FINISH
again.  A job that fails on an unsent prompt may be blocked by an empty
draft: read the buffer's mentat--prompt-draft, and set it to nil only
when it is the empty string; ask Bob about any real text.
Use CLEAN only for :FORCE or a linked worktree outside .worktrees.  Use
CLEAN-CHILDREN only when Bob asks to clean up an orchestrator's
sub-sessions.  With :SESSION-IDS, clean finished grandchildren first by
calling it with their own parent, deepest level first: selective cleanup
refuses a kill that would cascade to an unselected descendant."))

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
Return a JSON object with the job's name and log file.  This is a worktree
setup job, unrelated to mentat-kernel:start-job."
  (let* ((log (uiop:xdg-cache-home "mentat" "jobs"
                                   (format nil "~A-~D.log" name (get-universal-time))))
         (process (progn (ensure-directories-exist log)
                         (uiop:launch-program command :directory directory
                                                      :output log :if-output-exists :supersede
                                                      :error-output :output :input nil))))
    (sb-thread:with-mutex (*jobs-lock*)
      (push (list name (uiop:native-namestring log) process) *jobs*))
    (obj "name" name "log" (uiop:native-namestring log))))

(defun setup-jobs ()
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
Each returns a job from WORKTREE:START-JOB, which runs a command in the
background with its output in a log file, or NIL.  CREATE does not wait for
them; WORKTREE::SETUP-JOBS lists the jobs with their status.")

;;; Creation

(defun create (repository branch &key start-point (setup *setup-functions*))
  "Create BRANCH from START-POINT in a new worktree of REPOSITORY.
START-POINT defaults to the main checkout's branch, or local main if detached.
Place it under the main checkout's .worktrees directory, replacing slashes
in BRANCH with dashes for the directory only.  Call SETUP functions with the
new directory.  Return its directory, branch and setup jobs."
  (dolist (value (if start-point (list branch start-point) (list branch)))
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
      (git repository (list "worktree" "add" "-b" branch "--" (string-right-trim "/" target)
                            (or start-point (record-value main "branch ") "refs/heads/main"))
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
REMOTE is :CHECK, :DELETE or :KEEP for a branch that still exists on origin;
:CHECK changes nothing and returns confirmation_required when it does.
Refuse dirty worktrees and branches whose commits are in none of the local
default branch, the main checkout's branch or a remote branch, and not
squash-merged into origin's default branch.  FORCE discards uncommitted and
untracked changes; the commit checks still apply.  Untracked symbolic links
into the main checkout, as setup creates, are removed first when they are
the only changes."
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
PARENT-ID is usually (mentat-kernel:session-id).  CLEAN each worktree under
.worktrees that the sub-sessions use, and kill sub-sessions elsewhere.  A
worktree that CLEAN refuses or that needs remote confirmation keeps its
sessions, and durable sub-sessions are kept.  REMOTE is :CHECK, :DELETE or
:KEEP, as for CLEAN.

SESSION-IDS, when supplied, is a list or vector of exact direct-child IDs to
clean, such as the approved finished children; empty means no cleanup.
Selective cleanup keeps a worktree whose removal would affect another
session, and refuses a kill whose ordinary cascade would kill an unselected
descendant.  Omit SESSION-IDS only when Bob authorizes cleaning every
sub-session.  Return removed worktrees, killed session IDs, directories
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
