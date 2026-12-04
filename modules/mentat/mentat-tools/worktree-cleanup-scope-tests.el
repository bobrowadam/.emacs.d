;;; worktree-cleanup-scope-tests.el --- Selective cleanup regression tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'worktree-cleanup-scope)

(ert-deftest bob/mentat-scoped-worktree-protects-unselected-roots ()
  (let* ((directory (file-name-as-directory (file-truename temporary-file-directory)))
         (selected (mentat--registry-entry-create :session-id "selected" :parent-id "owner"
                                                  :root directory))
         (other (mentat--registry-entry-create :session-id "other" :parent-id "another-owner"
                                               :root (expand-file-name "nested/" directory))))
    (cl-letf (((symbol-function 'mentat--registry-list) (lambda () (list selected other)))
              ((symbol-function 'mentat--registry-read) (lambda () (list selected other))))
      (let ((err (should-error (mentat--sessions-request-starter
                                `((operation . "check-scoped-worktree") (directory . ,directory)
                                  (parent_id . "owner") (session_ids . ("selected")))))))
        (should (string-match-p "unselected session other" (error-message-string err)))))))

(ert-deftest bob/mentat-scoped-child-refuses-cascade-and-alias ()
  (let* ((selected (mentat--registry-entry-create :session-id "selected" :parent-id "owner"
                                                  :root "/" :session-file "/example.jsonl"))
         (grandchild (mentat--registry-entry-create :session-id "grandchild" :parent-id "selected"))
         (alias (mentat--registry-entry-create :session-id "alias" :session-file "/example.jsonl"))
         (request '((operation . "kill-scoped-child") (parent_id . "owner") (session_id . "selected")))
         killed)
    (cl-letf (((symbol-function 'mentat--registry-list) (lambda () (list selected grandchild)))
              ((symbol-function 'mentat--registry-read) (lambda () (list selected grandchild alias)))
              ((symbol-function 'mentat--sessions-worktree-blocker) #'ignore)
              ((symbol-function 'mentat--kill-entry)
               (lambda (entry)
                 (push entry killed)
                 (mentat--registry-entry-session-id entry))))
      (let ((err (should-error (mentat--sessions-request-starter request))))
        (should (string-match-p "unselected session grandchild" (error-message-string err))))
      (setf (mentat--registry-entry-durable grandchild) t)
      (let ((err (should-error (mentat--sessions-request-starter request))))
        (should (string-match-p "transcript alias alias" (error-message-string err))))
      (setf (mentat--registry-entry-session-file alias) "/other.jsonl"
            (mentat--registry-entry-parent-id selected) "another-owner")
      (let ((err (should-error (mentat--sessions-request-starter request))))
        (should (string-match-p "no longer a non-durable direct child" (error-message-string err))))
      (should-not killed)
      ;; A durable descendant outside the kill plan does not block cleanup.
      (setf (mentat--registry-entry-parent-id selected) "owner")
      (should (equal (alist-get 'killed_session_ids (mentat--sessions-request-starter request))
                     ["selected"]))
      (should (equal killed (list selected))))))

(ert-deftest bob/mentat-scoped-worktree-rechecks-before-retirement ()
  (let* ((directory (file-name-as-directory (file-truename temporary-file-directory)))
         (record (vector (concat "worktree " (directory-file-name directory))))
         (selected (mentat--registry-entry-create :session-id "selected" :parent-id "owner"
                                                  :root directory))
         (entries (list selected))
         rejected killed)
    (cl-letf (((symbol-function 'mentat--registry-list) (lambda () entries))
              ((symbol-function 'mentat--registry-read) (lambda () entries))
              ((symbol-function 'mentat--sessions-worktree-blocker) #'ignore)
              ((symbol-function 'mentat--sessions-check-worktree-buffers) #'ignore)
              ((symbol-function 'mentat--sessions-check-worktree-record) #'ignore)
              ((symbol-function 'mentat--kill-entry) (lambda (entry) (push entry killed)))
              ((symbol-function 'mentat--sessions-worktree-git)
               (lambda (_directory args success _failure)
                 (when (equal (car args) "worktree")
                   ;; The ordinary kill plan still contains the very same ID.
                   (setf (mentat--registry-entry-parent-id selected) "another-owner"))
                 (funcall success ""))))
      (funcall (bob/mentat-remove-scoped-worktree directory directory record "owner" '("selected"))
               (lambda (_) (ert-fail "Unexpected removal"))
               (lambda (reason) (setq rejected reason)) #'ignore)
      (should (string-match-p "no longer a non-durable direct child" rejected))
      (should-not killed)
      (should-not (gethash directory bob/mentat-worktree-cleanup-scopes)))))

;;; worktree-cleanup-scope-tests.el ends here
