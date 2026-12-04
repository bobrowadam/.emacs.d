;;; worktree-cleanup-scope.el --- Guard selective Mentat cleanup -*- lexical-binding: t; -*-

(require 'mentat-sessions)
(require 'seq)

(defvar bob/mentat-worktree-cleanup-scopes (make-hash-table :test #'equal)
  "Pending selective removals, keyed by canonical worktree directory.")

(defun bob/mentat-check-cleanup-scope (entries parent-id session-ids)
  "Require ENTRIES to be exactly SESSION-IDS, non-durable children of PARENT-ID."
  (dolist (entry entries)
    (let ((id (mentat--registry-entry-session-id entry)))
      (unless (member id session-ids)
        (user-error "Cleanup would remove unselected session %s" id))
      (unless (and (equal parent-id (mentat--registry-entry-parent-id entry))
                   (not (mentat--registry-entry-durable entry)))
        (user-error "Session %s is no longer a non-durable direct child" id))))
  (let ((missing (seq-difference session-ids (mapcar #'mentat--registry-entry-session-id entries))))
    (when missing
      (user-error "Selected sessions moved before cleanup: %s" (string-join missing ", "))))
  ;; Registry removal also forgets stale IDs for the same transcript.
  (let ((registry (mentat--registry-read)))
    (dolist (entry entries)
      (when-let* ((file (mentat--registry-entry-session-file entry))
                  (alias (seq-find
                          (lambda (other)
                            (and (not (equal (mentat--registry-entry-session-id entry)
                                             (mentat--registry-entry-session-id other)))
                                 (equal file (mentat--registry-entry-session-file other))))
                          registry)))
        (user-error "Cleanup would also forget transcript alias %s"
                    (mentat--registry-entry-session-id alias))))))

(defun bob/mentat-worktree-cleanup-blockers (original entries directory archive-displayed)
  "Check pending scope at both worktree preflights, before retirement."
  (when-let* ((scope (gethash directory bob/mentat-worktree-cleanup-scopes)))
    (apply #'bob/mentat-check-cleanup-scope entries scope))
  (funcall original entries directory archive-displayed))

(defun bob/mentat-remove-scoped-worktree (directory main expected parent-id session-ids)
  "Return the usual removal starter, restricted to PARENT-ID's SESSION-IDS."
  (let ((start (mentat--sessions-remove-worktree-starter directory main expected nil nil nil)))
    (lambda (resolve reject on-cancel)
      (when (gethash directory bob/mentat-worktree-cleanup-scopes)
        (user-error "Selective cleanup is already in progress: %s" directory))
      (puthash directory (list parent-id session-ids) bob/mentat-worktree-cleanup-scopes)
      (cl-labels ((release () (remhash directory bob/mentat-worktree-cleanup-scopes)))
        (condition-case err
            (funcall start
                     (lambda (value) (release) (funcall resolve value))
                     (lambda (reason) (release) (funcall reject reason))
                     (lambda (register)
                       (funcall on-cancel (lambda () (release) (funcall register)))))
          ((error quit) (release) (signal (car err) (cdr err))))))))

(defun bob/mentat-scoped-cleanup-request (original request)
  "Handle private guarded cleanup requests; delegate all others to ORIGINAL."
  (let-alist request
    (pcase .operation
      ("kill-scoped-child"
       (let* ((entry (mentat--sessions-find-entry .session_id))
              (directory (mentat--registry-entry-root entry)))
         (bob/mentat-check-cleanup-scope (car (mentat--registry-kill-plan (list entry)))
                                        .parent_id (list .session_id))
         (when-let* ((reason (mentat--sessions-worktree-blocker entry directory nil)))
           (user-error "%s" reason))
         (mentat--sessions-kill entry)))
      ("check-scoped-worktree"
       (let* ((directory (file-name-as-directory (file-truename .directory)))
              (roots (mentat--sessions-worktree-entries directory)))
         (bob/mentat-check-cleanup-scope (car (mentat--registry-kill-plan roots))
                                        .parent_id .session_ids)
         '((in_scope . t))))
      ("remove-scoped-worktree"
       (bob/mentat-remove-scoped-worktree
        (file-name-as-directory (file-truename .directory)) .main .expected .parent_id .session_ids))
      (_ (funcall original request)))))

(advice-add 'mentat--sessions-request-starter :around #'bob/mentat-scoped-cleanup-request)
(advice-add 'mentat--sessions-worktree-blockers :around #'bob/mentat-worktree-cleanup-blockers)

(provide 'worktree-cleanup-scope)
;;; worktree-cleanup-scope.el ends here
