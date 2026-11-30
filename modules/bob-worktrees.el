;;; bob-worktrees.el --- Private worktree creation -*- lexical-binding: t; -*-

;;; Commentary:
;; Noninteractive worktree creation and shared post-creation setup.

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'seq)
(require 'subr-x)

(defvar bob/worktree-setup-functions nil
  "Functions called with a newly created worktree directory.
Functions may return a background process; creation does not wait for setup.")

(defun bob/update-graphify-worktree (directory)
  "Asynchronously update an existing Graphify graph for DIRECTORY."
  (when-let* ((program (executable-find "graphify-worktree-update")))
    (let ((process-connection-type nil))
      (start-process "graphify-worktree-update" nil
                     program (expand-file-name directory)))))

(add-hook 'bob/worktree-setup-functions #'bob/update-graphify-worktree)

(defun bob/prepare-worktree (directory)
  "Remember DIRECTORY and return processes started by its setup functions."
  (when-let* ((project (project-current nil directory)))
    (project-remember-project project))
  (seq-filter #'processp
              (mapcar (lambda (setup) (funcall setup directory))
                      bob/worktree-setup-functions)))

(defun bob/create-worktree (directory branch start-point success failure)
  "Create BRANCH from START-POINT in DIRECTORY's main repository.
Place it under the main checkout's .worktrees directory, replacing slashes
in BRANCH with dashes for the directory name only.  DIRECTORY may be a
linked worktree or a subdirectory.  Never visit a buffer or overwrite a path.
Call SUCCESS with an alist containing directory, branch, and setup processes.
Call FAILURE with error text.  Return a cancellation function.  Cancellation
stops Git but does not undo a branch or worktree already created."
  (unless (and (stringp directory) (file-directory-p directory)
               (not (file-remote-p directory)))
    (user-error "Worktree source must be an existing local directory"))
  (dolist (value (list branch start-point))
    (unless (and (stringp value) (not (string-blank-p value))
                 (not (string-prefix-p "-" value)))
      (user-error "Branch and starting revision must be explicit names")))
  (let ((source (file-name-as-directory (expand-file-name directory)))
        process cancelled target)
    (cl-labels
        ((fail (text)
           (unless cancelled (funcall failure text)))
         (run (args next)
           (let ((output "")
                 (default-directory source)
                 (process-environment (cons "LEFTHOOK=0" process-environment)))
             (setq process
                   (make-process
                    :name "worktree-create" :connection-type 'pipe :noquery t
                    :command (cons "git" args)
                    :filter (lambda (_child chunk)
                              (setq output (truncate-string-to-width
                                            (concat output chunk) 16000)))
                    :sentinel
                    (lambda (child _event)
                      (when (and (not cancelled)
                                 (memq (process-status child) '(exit signal)))
                        (if (and (eq (process-status child) 'exit)
                                 (zerop (process-exit-status child)))
                            (condition-case err
                                (funcall next output)
                              (error (fail (error-message-string err))))
                          (fail (format "Git failed (%s): %s"
                                        (process-exit-status child) output)))))))))
         (created (_output)
           (condition-case err
               (let ((setup (bob/prepare-worktree target)))
                 (funcall success
                          `((directory . ,target) (branch . ,branch)
                            (setup-processes . ,(mapcar #'process-name setup))
                            (setup-buffers . ,(delq nil
                              (mapcar (lambda (child)
                                        (when-let* ((buffer (process-buffer child)))
                                          (buffer-name buffer))) setup))))))
             (error (fail (format "Worktree created at %s, but setup failed: %s. Do not recreate it."
                                  target (error-message-string err))))))
         (listed (output)
           (let* ((fields (split-string output "\0"))
                  (first (car fields)))
             (unless (and (string-prefix-p "worktree " first)
                          (not (member "bare" (seq-take-while
                                                (lambda (s) (not (string-empty-p s)))
                                                fields))))
               (error "Worktree creation requires a non-bare main checkout"))
             (setq target (expand-file-name
                           (concat ".worktrees/" (string-replace "/" "-" branch))
                           (substring first (length "worktree "))))
             (when (or (file-exists-p target) (file-symlink-p target))
               (error "Worktree destination already exists: %s" target))
             (run (list "worktree" "add" "-b" branch "--" target start-point)
                  #'created))))
      (run (list "check-ref-format" "--branch" branch)
           (lambda (_output)
             (run '("worktree" "list" "--porcelain" "-z") #'listed)))
      (lambda ()
        (setq cancelled t)
        (when (process-live-p process) (delete-process process))))))

(defun bob/clean-worktree (directory remote-policy success failure
                                     &optional remove-function check-function force
                                     confirm-function)
  "Remove worktree DIRECTORY and its associated branches.
REMOTE-POLICY is `check', `delete', `keep', or a function called with the
branch name when that branch exists on origin.  `check' calls SUCCESS with a
confirmation-required result without changing anything when the remote branch
exists.  DELETE removes it; KEEP preserves it.  A policy function should return
non-nil to delete it.

When FORCE is non-nil, pass --force to `git worktree remove' to discard
uncommitted and untracked changes.  Commit-preservation checks still apply.
Use REMOVE-FUNCTION, when non-nil, instead of `git worktree remove'; that
function is responsible for applying FORCE.  This lets interactive callers
retain their own confirmation behavior.

Call CONFIRM-FUNCTION with the target after verifying that it is a linked
worktree, before checking the remote.  If it returns nil, call FAILURE
without making changes.  Call CHECK-FUNCTION with the target immediately
before removal.  It may signal an error to stop cleanup.
Call SUCCESS with cleanup metadata or FAILURE with error text.
Return a cancellation function."
  (unless (and (stringp directory) (file-directory-p directory)
               (not (file-remote-p directory)))
    (user-error "Worktree must be an existing local directory"))
  (unless (or (memq remote-policy '(check delete keep))
              (functionp remote-policy))
    (user-error "Remote policy must be check, delete, keep, or a function"))
  (let ((target (file-name-as-directory (file-truename directory)))
        source branch process settled remote-exists delete-remote)
    (cl-labels
        ((fail (text)
           (unless settled
             (setq settled t)
             (funcall failure text)))
         (succeed (value)
           (unless settled
             (setq settled t)
             (funcall success value)))
         (run (working-directory args accepted next &optional program)
           (let ((output "")
                 (default-directory working-directory))
             (setq process
                   (make-process
                    :name "worktree-clean" :connection-type 'pipe :noquery t
                    :command (cons (or program "git") args)
                    :filter (lambda (_child chunk)
                              (setq output (truncate-string-to-width
                                            (concat output chunk) 16000)))
                    :sentinel
                    (lambda (child _event)
                      (when (and (not settled)
                                 (memq (process-status child) '(exit signal)))
                        (let ((status (process-exit-status child)))
                          (if (memq status accepted)
                              (condition-case err
                                  (funcall next output status)
                                (error (fail (error-message-string err))))
                            (fail (format "Git failed (%s): %s" status output))))))))))
         (finish ()
           (succeed `((directory . ,target) (branch . ,branch)
                      (remote-branch-existed . ,(and remote-exists t))
                      (remote-branch-deleted . ,(and delete-remote t)))))
         (delete-remote-branch (_output _status)
           (finish))
         (delete-local-branch (_output _status)
           (if delete-remote
               (run source
                    (list "push" "origin" "--delete"
                          (concat "refs/heads/" branch))
                    '(0) #'delete-remote-branch)
             (finish)))
         (removed ()
           (project-forget-projects-under target t)
           (if branch
               (run source (list "branch" "-D" "--" branch)
                    '(0) #'delete-local-branch)
             (finish)))
         (remove-worktree ()
           (when check-function (funcall check-function target))
           (if remove-function
               (progn (funcall remove-function target) (removed))
             (run source (append '("worktree" "remove")
                                 (when force '("--force"))
                                 (list "--" target))
                  '(0) (lambda (_output _status) (removed)))))
         (unpreserved ()
           (fail (format (concat "Branch %s has commits that no remaining remote "
                                 "branch contains and that origin's default branch "
                                 "lacks; push or merge it first")
                         branch)))
         ;; Deleting the local branch must not lose its commits.  Accept the
         ;; local default branch or a remote branch that keeps them, or a
         ;; default branch that already has their changes, as after a squash
         ;; merge.
         (check-preserved ()
           (if branch
               (run source '("symbolic-ref" "--short" "refs/remotes/origin/HEAD")
                    '(0) #'default-found)
             (remove-worktree)))
         (default-found (output _status)
           (run source (list "for-each-ref" "--format=%(refname)" "--contains"
                             (concat "refs/heads/" branch) "refs/remotes/"
                             (concat "refs/heads/"
                                     (string-remove-prefix "origin/" (string-trim output))))
                '(0) #'remote-refs-listed))
         (remote-refs-listed (output _status)
           (if (seq-remove (lambda (ref)
                             (and delete-remote
                                  (equal ref (concat "refs/remotes/origin/" branch))))
                           (split-string output "\n" t))
               (remove-worktree)
             (run source (list "merge-tree" "--write-tree" "refs/remotes/origin/HEAD"
                               (concat "refs/heads/" branch))
                  '(0 1) #'merged)))
         (check-squash-merge ()
           ;; Later edits can make a simulated merge conflict even when the
           ;; complete branch patch was already squash-merged into the default.
           (run source (list "merge-base" "refs/remotes/origin/HEAD"
                             (concat "refs/heads/" branch))
                '(0)
                (lambda (base _status)
                  (setq base (string-trim base))
                  (run source
                       (list "-o" "pipefail" "-c"
                             "git diff \"$1\" \"$2\" | git patch-id --stable"
                             "worktree-patch-id" base
                             (concat "refs/heads/" branch))
                       '(0)
                       (lambda (output _status)
                         (if-let* ((patch (car (split-string output))))
                             (run source
                                  (list "-o" "pipefail" "-c"
                                        (concat "git log --no-merges --pretty=medium -p "
                                                "\"$1..$2\" | git patch-id --stable | "
                                                "awk -v patch=\"$3\" "
                                                "'$1 == patch { print $2 }'")
                                        "worktree-squash-match" base
                                        "refs/remotes/origin/HEAD" patch)
                                  '(0)
                                  (lambda (matches _status)
                                    (if (string-blank-p matches)
                                        (unpreserved)
                                      (remove-worktree)))
                                  "bash")
                           (unpreserved)))
                       "bash"))))
         (merged (output status)
           (if (/= status 0)
               (check-squash-merge)
             (let ((tree (car (split-string output "\n" t))))
               (run source '("rev-parse" "refs/remotes/origin/HEAD^{tree}") '(0)
                    (lambda (default _status)
                      (if (equal (string-trim default) tree)
                          (remove-worktree)
                        (check-squash-merge)))))))
         (apply-remote-policy ()
           (cond
            ((not remote-exists) (check-preserved))
            ((eq remote-policy 'check)
             (succeed `((directory . ,target) (branch . ,branch)
                        (remote-branch-existed . t)
                        (confirmation-required . t))))
            (t
             (setq delete-remote
                   (if (memq remote-policy '(delete keep))
                       (eq remote-policy 'delete)
                     (funcall remote-policy branch)))
             (check-preserved))))
         (remote-checked (_output status)
           (setq remote-exists (zerop status))
           (apply-remote-policy))
         (origin-checked (_output status)
           (if (zerop status)
               (run source
                    (list "ls-remote" "--exit-code" "--heads" "origin"
                          (concat "refs/heads/" branch))
                    '(0 2) #'remote-checked)
             (setq remote-exists nil)
             (apply-remote-policy)))
         (listed (output _status)
           (let* ((records (split-string output "\0\0" t))
                  (main-fields (split-string (car records) "\0" t))
                  (main-field (car main-fields))
                  (record
                   (seq-find
                    (lambda (entry)
                      (let* ((fields (split-string entry "\0" t))
                             (field (car fields)))
                        (and (string-prefix-p "worktree " field)
                             (file-equal-p
                              target
                              (substring field (length "worktree "))))))
                    records)))
             (unless (and (string-prefix-p "worktree " main-field) record)
               (error "Directory is not a registered Git worktree: %s" target))
             (setq source
                   (file-name-as-directory
                    (substring main-field (length "worktree "))))
             (when (file-equal-p target source)
               (error "Cannot clean the primary worktree: %s" target))
             (setq branch
                   (when-let* ((field
                                (seq-find
                                 (lambda (value)
                                   (string-prefix-p "branch refs/heads/" value))
                                 (split-string record "\0" t))))
                     (substring field (length "branch refs/heads/"))))
             (cond
              ((and confirm-function (not (funcall confirm-function target)))
               (fail "Worktree removal declined"))
              (branch
               (run source '("config" "--get" "remote.origin.url")
                    '(0 1) #'origin-checked))
              (t (apply-remote-policy))))))
      (run target '("worktree" "list" "--porcelain" "-z") '(0) #'listed)
      (lambda ()
        (setq settled t)
        (when (process-live-p process) (delete-process process))))))

(provide 'bob-worktrees)
;;; bob-worktrees.el ends here
