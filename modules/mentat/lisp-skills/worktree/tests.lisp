;;;; tests.lisp --- Worktree lifecycle against a scratch repository

(defpackage #:worktree-tests
  (:use #:cl)
  (:import-from #:mentat-http #:jget)
  (:export #:run-tests))

(in-package #:worktree-tests)

(defun sh (directory command)
  (multiple-value-bind (output errors status)
      (mentat-kernel:run-command (list "sh" "-c" command) )
    (declare (ignore output))
    (unless (zerop status) (error "~A failed in ~A: ~A" command directory errors))))

(defun in (directory command) (sh directory (format nil "cd '~A' && ~A" directory command)))

(defun expect-error (message thunk)
  (let ((condition (handler-case (progn (funcall thunk) nil) (error (condition) condition))))
    (assert (and condition (search message (princ-to-string condition)))
            (condition) "Expected an error containing ~S, got ~S." message condition)))

(defmacro with-emacs-stubs (&body body)
  "Run BODY with the Emacs calls replaced, so tests leave Emacs untouched."
  (let ((saved (gensym)))
    `(let ((,saved (mapcar (lambda (name) (cons name (fdefinition name)))
                           '(mentat-emacs:remember-project mentat-emacs:forget-projects-under
                             mentat-emacs:unsaved-buffers sessions:directory-blockers
                             sessions:kill-directory-sessions))))
       (unwind-protect
            (progn
              (setf (fdefinition 'mentat-emacs:remember-project) (constantly t)
                    (fdefinition 'mentat-emacs:forget-projects-under) (constantly 0)
                    (fdefinition 'mentat-emacs:unsaved-buffers) (constantly #())
                    (fdefinition 'sessions:directory-blockers) (constantly #())
                    (fdefinition 'sessions:kill-directory-sessions) (constantly #()))
              ,@body)
         (loop for (name . function) in ,saved do (setf (fdefinition name) function))))))

(defun test-deferred-cleanup (main)
  (let* ((target (jget (worktree:create main "feature/deferred" :setup nil) "directory"))
         (checks 0)
         (job nil)
         (stubs `((mentat-kernel:start-job . ,(lambda (name function &key detached directory)
                                               (declare (ignore name))
                                               (assert detached)
                                               (assert (equal (truename directory) (truename main)))
                                               (setf job function)
                                               "test-job"))
                  (sessions:directory-blockers . ,(lambda (directory)
                                                   (assert (probe-file directory))
                                                   (if (= 1 (incf checks))
                                                       #("Session is displayed") #())))))
         (saved (mapcar (lambda (pair) (cons (car pair) (fdefinition (car pair)))) stubs)))
    (in target "git push -q origin feature/deferred")
    (unwind-protect
         (progn
           (loop for (name . function) in stubs do (setf (fdefinition name) function))
           (assert (equal "test-job" (worktree:clean-when-ready target :remote :keep)))
           (assert (probe-file target))
           (assert (zerop checks))
           (let ((result (funcall job)))
             (assert (>= checks 2))
             (assert (jget result "remote_branch_existed"))
             (assert (not (jget result "remote_branch_deleted")))
             (assert (not (probe-file target)))))
      (loop for (name . function) in saved do (setf (fdefinition name) function)))))

(defun test-clean-children (main)
  (let* ((done (jget (worktree:create main "child/done" :setup nil) "directory"))
         (unpushed (jget (worktree:create main "child/unpushed" :setup nil) "directory"))
         (durable (jget (worktree:create main "child/durable" :setup nil) "directory"))
         (killed '())
         (stubs `((sessions:list-children
                   . ,(lambda (parent)
                        (assert (equal "owner" parent))
                        (vector (mentat-http:obj "session_id" "done" "directory" done "durable" nil)
                                (mentat-http:obj "session_id" "main" "directory" main "durable" nil)
                                (mentat-http:obj "session_id" "unpushed" "directory" unpushed "durable" nil)
                                (mentat-http:obj "session_id" "durable" "directory" durable "durable" t))))
                  (sessions:kill . ,(lambda (id) (push id killed)
                                      (mentat-http:obj "killed_session_ids" (vector id))))
                  (sessions:kill-directory-sessions . ,(lambda (directory)
                                                        (assert (equal directory done))
                                                        (vector "done")))))
         (saved (mapcar (lambda (pair) (cons (car pair) (fdefinition (car pair)))) stubs)))
    (in unpushed "echo u > u && git add u && git commit -qm u")
    (unwind-protect
         (progn
           (loop for (name . function) in stubs do (setf (fdefinition name) function))
           (let ((result (worktree:clean-children "owner" :check)))
             (assert (not (probe-file done)))
             (assert (probe-file unpushed))
             (assert (probe-file durable))
             ;; Only sessions outside worktrees are killed directly.
             (assert (equal '("main") killed))
             (assert (equalp #("done" "main") (jget result "sessions_killed")))
             (assert (= 1 (length (jget result "worktrees_removed"))))
             (assert (equal "durable" (jget (aref (jget result "kept") 1) "reason")))
             (assert (search "push or merge" (jget (aref (jget result "kept") 0) "reason")))))
      (loop for (name . function) in saved do (setf (fdefinition name) function)))))

(defun run-tests ()
  (let* ((root (uiop:native-namestring
                (uiop:ensure-directory-pathname
                 (uiop:tmpize-pathname (uiop:subpathname (uiop:temporary-directory) "worktree-test")))))
         (main (concatenate 'string root "main/")))
    (unwind-protect
         (with-emacs-stubs
           (sh root (format nil "rm -f '~A' && mkdir -p '~A' && cd '~A' && git init -q --bare origin.git && git clone -q origin.git main 2>/dev/null"
                            (string-right-trim "/" root) root root))
           (in main "git checkout -q -b main && echo a > a && git add a && git -c user.name=t -c user.email=t@t commit -qm init && git push -q origin main && git remote set-head origin main && git config user.name t && git config user.email t@t")
           (let ((a (jget (worktree:create main "feature/a" :setup nil) "directory")))
             (assert (search ".worktrees/feature-a/" a))
             (expect-error "already exists" (lambda () (worktree:create main "feature/a" :setup nil)))
             (expect-error "explicit names" (lambda () (worktree:create main "-x" :setup nil)))
             (expect-error "main checkout" (lambda () (worktree:clean main)))
             ;; Unpushed commits are never lost.
             (in a "echo b > b && git add b && git commit -qm b")
             (expect-error "push or merge it first" (lambda () (worktree:clean a)))
             ;; An existing remote branch needs confirmation, then is kept.
             (in a "git push -q origin feature/a")
             (assert (eq t (jget (worktree:clean a) "confirmation_required")))
             (assert (probe-file a))
             (assert (null (jget (worktree:clean a :remote :keep) "remote_branch_deleted")))
             (assert (not (probe-file a))))
           ;; Deleting the remote branch would lose its only copy of the commits.
           (let ((c (jget (worktree:create main "feature/c" :setup nil) "directory")))
             (in c "echo c > c && git add c && git commit -qm c && git push -q origin feature/c")
             (expect-error "push or merge it first" (lambda () (worktree:clean c :remote :delete))))
           ;; A squash merge preserves the branch even after main edits the same file.
           (let ((b (jget (worktree:create main "feature/b" :setup nil) "directory")))
             (in b "printf 'x\\n' > s && git add s && git commit -qm s1 && printf 'x\\ny\\n' > s && git commit -qam s2")
             (in main "git merge -q --squash feature/b && git commit -qm squash && printf 'z\\n' > s && git commit -qam later && git push -q origin main && git fetch -q")
             (in b "echo dirty > a")
             (expect-error "--force" (lambda () (worktree:clean b)))
             (worktree:clean b :force t)
             (assert (not (probe-file b))))
           (test-deferred-cleanup main)
           (test-clean-children main)
           (format t "Worktree skill tests passed.~%"))
      (uiop:delete-directory-tree (pathname root) :validate t :if-does-not-exist :ignore))))
