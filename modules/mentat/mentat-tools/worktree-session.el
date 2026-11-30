;;; worktree-session.el --- Close a Mentat worktree session -*- lexical-binding: t; -*-

;;; Commentary:
;; Interactive cleanup using the private Git worktree lifecycle.

;;; Code:

(require 'cl-lib)
(require 'bob-worktrees)
(require 'mentat)
(require 'mentat-directory)
(require 'mentat-collection)
(require 'seq)

(defun bob/mentat--worktree-sessions (directory)
  "Return registered sessions rooted in DIRECTORY or its subdirectories."
  (seq-filter
   (lambda (entry)
     (let ((root (mentat--registry-entry-root entry)))
       (and (not (file-remote-p root))
            (or (file-equal-p root directory)
                (file-in-directory-p root directory)))))
   (mentat--registry-list)))

(defun bob/mentat--check-worktree-buffers (directory)
  "Refuse to remove DIRECTORY if it contains unsaved buffers."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and buffer-file-name (buffer-modified-p)
                 (not (file-remote-p buffer-file-name))
                 (file-in-directory-p buffer-file-name directory))
        (user-error "Worktree has an unsaved buffer: %s" (buffer-name))))))

(defun bob/mentat--check-worktree-session (view directory)
  "Refuse cleanup unless VIEW alone uses DIRECTORY and has no pending work."
  (unless (buffer-live-p (mentat--buffer-buffer view))
    (user-error "Mentat conversation has already closed"))
  (unless (and (equal "idle" (mentat--buffer-status view))
               (mentat--directory-idle-p view)
               (zerop (mentat--buffer-background-agent-count view)))
    (user-error "Mentat conversation must be idle with no queued or background work"))
  (let* ((session (mentat--buffer-session view))
         (session-id (mentat--session-session-id session))
         (entries (bob/mentat--worktree-sessions directory)))
    (unless (and (= (length entries) 1)
                 (equal session-id
                        (mentat--registry-entry-session-id (car entries))))
      (user-error "Worktree must belong only to this registered Mentat session"))
    (when (mentat--collection-pending-p session-id)
      (user-error "Wait for the saved prompt collection to finish sending"))
    (when (file-in-directory-p (mentat--session-session-file session) directory)
      (user-error "Cannot remove a worktree containing its Pi transcript")))
  (bob/mentat--check-worktree-buffers directory))

;;;###autoload
(defun bob/mentat-kill-session-and-worktree (&optional force)
  "Remove the current session's linked worktree, then close the session.
With prefix argument FORCE, confirm discarding uncommitted and untracked
changes, listing dirty files.  Commit-preservation checks still apply.
Without FORCE, refuse dirty worktrees.  Preserve the Pi transcript.
Confirm removal of the worktree and local branch, and ask separately before
deleting a branch that still exists on origin.
Refuse busy sessions, other sessions sharing the worktree, unsaved buffers,
and the primary checkout.  Git cleanup failures leave the conversation open
unless the worktree has already been removed."
  (interactive "P")
  (mentat--with-live-conversation
    (let* ((view mentat--buffer-view)
           (buffer (mentat--buffer-buffer view))
           (directory (file-name-as-directory (file-truename mentat--buffer-root)))
           (session-id (mentat--session-session-id (mentat--buffer-session view))))
      (bob/mentat--check-worktree-session view directory)
      (when (yes-or-no-p
             (let ((collected (mentat--collection-count session-id)))
               (concat
                (when force
                  (with-temp-buffer
                    (let ((default-directory directory))
                      (unless (zerop (process-file "git" nil t nil "status"
                                                   "--porcelain" "--untracked-files=all"))
                        (user-error "Git status failed: %s" (buffer-string)))
                      (concat "FORCE removal will discard uncommitted and untracked changes.\n"
                              (buffer-string) "\n"))))
                (format "Remove worktree %s and its local branch, and close this session? "
                        directory)
                (when (> collected 0)
                  (format "Saved prompt collection items (%d) will be deleted. "
                          collected))
                "Pi history will remain. ")))
        (cl-labels
            ((close-session ()
               (condition-case err
                   (progn
                     (when (buffer-live-p buffer)
                       (unless (kill-buffer buffer)
                         (error "Worktree removed, but the session buffer refused to close")))
                     (mentat--registry-forget session-id)
                     (mentat--collection-forget session-id)
                     (message "Removed worktree %s and closed its session; Pi history preserved"
                              directory))
                 (error (display-warning 'bob-mentat (error-message-string err) :error))))
             (failed (reason)
               (if (file-directory-p directory)
                   (when (and (buffer-live-p buffer)
                              (equal "cleaning worktree" (mentat--buffer-status view)))
                     (mentat--buffer-set-status view "idle"))
                 (close-session))
               (display-warning 'bob-mentat (format "Worktree cleanup failed: %s" reason)
                                :error)))
          (bob/clean-worktree
           directory
           (lambda (branch)
             (yes-or-no-p (format "Also delete remote branch origin/%s? " branch)))
           (lambda (_result) (close-session))
           #'failed nil
           (lambda (target)
             (bob/mentat--check-worktree-session view target)
             (mentat--buffer-set-status view "cleaning worktree"))
           force))))))

(defun bob/mentat--offer-forgotten-worktree-cleanup (directory transcript)
  "Offer asynchronous cleanup of DIRECTORY, preserving TRANSCRIPT."
  (cl-labels
      ((warn (reason)
         (unless (equal reason "Worktree removal declined")
           (display-warning
            'bob-mentat
            (format (if (file-directory-p directory)
                        "Kept worktree %s: %s"
                      "Worktree %s removed, but branch cleanup failed: %s")
                    directory reason))))
       (check (target)
         (when (bob/mentat--worktree-sessions target)
           (user-error "A registered Mentat session uses the worktree"))
         (when (and transcript (file-in-directory-p transcript target))
           (user-error "Cannot remove a worktree containing its Pi transcript"))
         (bob/mentat--check-worktree-buffers target)))
    (condition-case err
        (progn
          (check directory)
          (bob/clean-worktree
           directory
           (lambda (branch)
             (condition-case nil
                 (yes-or-no-p (format "Also delete remote branch origin/%s? " branch))
               (quit (user-error "Worktree cleanup canceled"))))
           (lambda (_) (message "Removed worktree %s" directory))
           #'warn nil #'check nil
           (lambda (target)
             (check target)
             (condition-case nil
                 (yes-or-no-p (format "Also remove worktree %s and its local branch? "
                                      (directory-file-name target)))
               (quit nil)))))
      ((error quit) (warn (error-message-string err))))))

(defun bob/mentat--maybe-clean-forgotten-worktree (session-id directory)
  "Offer worktree cleanup after forgetting SESSION-ID in DIRECTORY."
  (when (and directory (not (file-remote-p directory)))
    (when-let* ((target (locate-dominating-file
                        (file-truename directory)
                        (lambda (dir)
                          (let ((parent (file-name-directory (directory-file-name dir))))
                            (and parent
                                 (equal ".worktrees" (file-name-nondirectory
                                                      (directory-file-name parent)))
                                 (file-regular-p (expand-file-name ".git" dir)))))))
                (entries (bob/mentat--worktree-sessions target))
                ((and (= (length entries) 1)
                      (equal session-id
                             (mentat--registry-entry-session-id (car entries))))))
      (run-at-time 0 nil #'bob/mentat--offer-forgotten-worktree-cleanup
                   target (mentat--registry-entry-session-file (car entries))))))

(add-hook 'mentat-forget-session-functions #'bob/mentat--maybe-clean-forgotten-worktree)

(provide 'worktree-session)
;;; worktree-session.el ends here
