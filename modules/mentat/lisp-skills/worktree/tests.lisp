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

(defun remove-worktree-fixture (directory main expected &key force session-id archive-displayed (sessions #()) roots)
  (declare (ignore session-id archive-displayed))
  (assert (equal expected (nth-value 2 (worktree::cleanup-target directory))))
  (worktree::git main (append '("worktree" "remove") (and force '("--force")) (list "--" directory)))
  (mentat-http:obj "sessions_closed" sessions "roots" roots))

(defmacro with-emacs-stubs (&body body)
  "Run BODY with the Emacs calls replaced, so tests leave Emacs untouched."
  (let ((saved (gensym)))
    `(let ((,saved (mapcar (lambda (name) (cons name (fdefinition name)))
                           '(mentat-emacs:remember-project mentat-emacs:forget-projects-under
                             mentat-emacs:unsaved-buffers sessions:directory-blockers
                             sessions:remove-worktree))))
       (unwind-protect
            (progn
              (setf (fdefinition 'mentat-emacs:remember-project) (constantly t)
                    (fdefinition 'mentat-emacs:forget-projects-under) (constantly 0)
                    (fdefinition 'mentat-emacs:unsaved-buffers) (constantly #())
                    (fdefinition 'sessions:directory-blockers) (constantly #())
                    (fdefinition 'sessions:remove-worktree) #'remove-worktree-fixture)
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
                  (sessions:remove-worktree . ,(lambda (directory main expected &rest args)
                                               (assert (equal directory done))
                                               (apply #'remove-worktree-fixture directory main expected
                                                      :sessions #("done") args)))))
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

(defmacro with-stubs ((&rest bindings) &body body)
  (let ((saved (gensym)))
    `(let ((,saved (mapcar (lambda (name) (cons name (fdefinition name))) ',(mapcar #'first bindings))))
       (unwind-protect
            (progn ,@(loop for (name value) in bindings collect `(setf (fdefinition ',name) ,value))
                   ,@body)
         (loop for (name . function) in ,saved do (setf (fdefinition name) function))))))

(defun test-finish-review (main)
  (let ((target (concatenate 'string main ".worktrees/pr-review-17/"))
        (other (concatenate 'string main ".worktrees/another-review/"))
        (ref "refs/mentat/review/17") (current "refs/mentat/review/17-current"))
    (in main "git update-ref refs/mentat/review/17 HEAD~1 && git update-ref refs/mentat/review/17-current HEAD~2 && git update-ref refs/mentat/review/18 HEAD")
    (with-stubs ((sessions:cleanup-state
                   (lambda (&key session-id directory archive-displayed)
                     (when directory (assert archive-displayed))
                     (unless directory (assert (equal "review" session-id)))
                     (mentat-http:obj "blockers" #() "roots"
                                      (vector (mentat-http:obj "session_id" "review" "directory" target "claims" #())))))
                 (sessions:claimed-sessions (constantly #())))
      (in main "git worktree add -q --detach .worktrees/pr-review-17 refs/mentat/review/17")
      (in main "git worktree add -q --detach .worktrees/another-review refs/mentat/review/17-current")
      (in target "echo dirty > a")
      (expect-error "modified or untracked" (lambda () (worktree:finish "review")))
      (in target "git restore a")
      (let ((result (worktree:finish "review")))
        (assert (not (probe-file target)))
        (assert (probe-file other))
        (assert (= 2 (length (jget result "review_refs_kept")))))
      (in main "git worktree remove .worktrees/another-review && git worktree add -q --detach .worktrees/pr-review-17 refs/mentat/review/17")
      (let ((result (worktree:finish target)))
        (assert (equalp (vector ref current) (jget result "review_refs_deleted")))
        (assert (not (probe-file target)))
        (in main "test $(git for-each-ref --format='%(refname)' refs/mentat/review/) = refs/mentat/review/18")))))

(defun test-finish-detached-review (main)
  "A detached .worktrees/review-N checkout owns refs/mentat/review/N."
  (let ((target (concatenate 'string main ".worktrees/review-21/")))
    ;; HEAD differs from the ref, so only the directory name identifies it.
    ;; The holder's name alone protects the ref.
    (in main "git update-ref refs/mentat/review/21 HEAD~1 && git worktree add -q --detach .worktrees/review-21 HEAD && git worktree add -q --detach .worktrees/hold/review-21 HEAD")
    (with-stubs ((sessions:cleanup-state
                   (lambda (&key session-id directory archive-displayed)
                     (assert (and directory archive-displayed (null session-id)))
                     (mentat-http:obj "blockers" #() "roots"
                                      (vector (mentat-http:obj "session_id" "gist" "directory" target "claims" #())))))
                 (sessions:claimed-sessions (constantly #())))
      (let ((result (worktree:finish target)))
        (assert (not (probe-file target)))
        (assert (search "another worktree" (jget result "review_refs_kept" 0 "reason"))))
      (in main "git worktree remove .worktrees/hold/review-21 && git worktree add -q --detach .worktrees/review-21 HEAD")
      (assert (equalp #("refs/mentat/review/21") (jget (worktree:finish target) "review_refs_deleted")))
      (assert (not (probe-file target))))))

(defun test-finish-session (main)
  (let (job killed
        (blockers #("A child is displayed"))
        (survivor (mentat-http:obj "session_id" "other" "directory" main "claims" #("github-pr:owner/repo#19"))))
    (in main "git update-ref refs/mentat/review/19 HEAD~2 && git remote add fixture git@github.com:owner/repo.git && git remote rename origin real-origin && git remote rename fixture origin")
    (unwind-protect
         (with-stubs ((sessions:cleanup-state
                        (lambda (&key session-id directory)
                          (assert (and (equal "old" session-id) (null directory)))
                          (mentat-http:obj "blockers" blockers "roots"
                                           (vector (mentat-http:obj "session_id" "old" "directory" main "claims" #("pr:19"))))))
                      (sessions:claimed-sessions (lambda () (if survivor (vector survivor) #())))
                      (sessions:kill
                        (lambda (id &key report-blockers interrupt)
                          (assert report-blockers)
                          (assert (not interrupt))
                          (push id killed)
                          (mentat-http:obj "killed_session_ids" #("old" "child"))))
                      (mentat-kernel:start-job
                        (lambda (name function &key detached directory)
                          (declare (ignore name))
                          (assert detached)
                          (assert (equal (truename directory) (truename main)))
                          (setf job function)
                          "finish-job")))
           (assert (equal "finish-job" (worktree:finish "old")))
           (assert (not killed))
           (setf blockers #())
           (let ((result (funcall job)))
             (assert (equal '("old") killed))
             (assert (equalp #("old" "child") (jget result "killed_session_ids")))
             (assert (search "another session" (jget result "review_refs_kept" 0 "reason"))))
           (setf survivor nil)
           (assert (equalp #("refs/mentat/review/19") (jget (worktree:finish "old") "review_refs_deleted"))))
      (in main "git remote remove origin && git remote rename real-origin origin"))))

(defun test-finish-deferred-worktree (main)
  (let* ((target (jget (worktree:create main "feature/finish" :setup nil) "directory"))
         (blockers #("Session is busy")) job)
    (in target "git push -q origin feature/finish")
    (with-stubs ((sessions:cleanup-state
                   (lambda (&key directory archive-displayed)
                     (assert (not archive-displayed))
                     (assert (equal (truename directory) (truename target)))
                     (mentat-http:obj "blockers" blockers "roots" #())))
                 (mentat-kernel:start-job
                   (lambda (name function &key detached directory)
                     (declare (ignore name directory))
                     (assert detached)
                     (setf job function)
                     "finish-worktree-job")))
      (assert (equal "finish-worktree-job" (worktree:finish target)))
      (setf blockers #())
      (in target "git commit --allow-empty -qm advanced")
      (expect-error "Worktree changed" job)
      (in target "git reset --hard -q origin/feature/finish")
      (assert (jget (worktree:finish target) "confirmation_required"))
      (assert (probe-file target))
      (worktree:finish target :remote :keep)
      (assert (not (probe-file target))))))

(defun test-finish-late-blocker-and-recovery (main)
  (let ((target (concatenate 'string main ".worktrees/pr-review-20/"))
        (ref "refs/mentat/review/20")
        (blocked t) job)
    (in main "git update-ref refs/mentat/review/20 $(echo review | git commit-tree HEAD^{tree} -p HEAD) && git worktree add -q --detach .worktrees/pr-review-20 refs/mentat/review/20")
    (with-stubs ((sessions:cleanup-state
                   (lambda (&key session-id directory archive-displayed)
                     (if directory (assert archive-displayed) (assert (equal session-id "review")))
                     (mentat-http:obj "blockers" #() "roots"
                                      (vector (mentat-http:obj "session_id" "review" "directory" target "claims" #())))))
                 (sessions:remove-worktree
                   (lambda (directory main expected &rest args)
                     (if blocked (mentat-http:obj "blockers" #("Session became busy"))
                         (apply #'remove-worktree-fixture directory main expected args))))
                 (sessions:claimed-sessions (constantly #()))
                 (sessions:kill
                   (lambda (id &key report-blockers)
                     (assert (and (equal id "review") report-blockers))
                     (mentat-http:obj "killed_session_ids" #("review"))))
                 (mentat-kernel:start-job
                   (lambda (name function &key detached directory)
                     (declare (ignore name directory))
                     (assert detached)
                     (setf job function)
                     "finish-late-blocker")))
      (assert (equal "finish-late-blocker" (worktree:finish "review")))
      (assert job)
      (assert (probe-file target))
      (in main "git show-ref --verify --quiet refs/mentat/review/20")
      (setf blocked nil)
      (in target "git commit --allow-empty -qm unpushed")
      (expect-error "Detached HEAD" (lambda () (worktree:finish target)))
      (assert (probe-file target))
      (in target "git reset -q --hard refs/mentat/review/20")
      (assert (equalp (vector ref) (jget (funcall job) "review_refs_deleted")))
      ;; Recreate the old partial-cleanup state: a registered session and a ref,
      ;; but no checkout.  Recovery must not need to recreate the checkout.
      (in main "git update-ref refs/mentat/review/20 $(echo recovery | git commit-tree HEAD^{tree} -p HEAD)")
      (assert (equalp (vector ref) (jget (worktree:finish "review") "review_refs_deleted")))
      (assert (not (probe-file target))))))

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
           (test-finish-review main)
           (test-finish-detached-review main)
           (test-finish-session main)
           (test-finish-deferred-worktree main)
           (test-finish-late-blocker-and-recovery main)
           (format t "Worktree skill tests passed.~%"))
      (uiop:delete-directory-tree (pathname root) :validate t :if-does-not-exist :ignore))))
