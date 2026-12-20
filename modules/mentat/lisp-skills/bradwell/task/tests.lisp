;;;; tests.lisp --- Offline tests for the task skill

(defpackage #:bradwell-task-tests
  (:use #:cl)
  (:import-from #:mentat-http #:parse-json #:jget)
  (:export #:run-tests))

(in-package #:bradwell-task-tests)

(defun expect-error (message thunk)
  (let ((condition (handler-case (progn (funcall thunk) nil)
                     (error (condition) condition))))
    (assert (and condition (search message (princ-to-string condition)))
            (condition) "Expected an error containing ~S, got ~S." message condition)))

(defun run-tests ()
  ;; Branch names keep the identifier and up to three significant words.
  (assert (equal "BRA-1484-migrate-claude-aws"
                 (task::branch-name (parse-json "{\"identifier\":\"BRA-1484\",\"title\":\"Migrate Claude to AWS Bedrock\"}"))))
  (assert (equal "task" (task::slug "The / of")))
  (assert (<= (length (task::slug "Internationalization localization accessibility")) 24))
  ;; In Progress wins; otherwise only an unambiguous started state.
  (flet ((issue (states) (parse-json (format nil "{\"team\":{\"states\":{\"nodes\":~A}}}" states))))
    (assert (equal "p" (jget (task::in-progress-state
                              (issue "[{\"id\":\"s\",\"name\":\"Doing\",\"type\":\"started\"},{\"id\":\"p\",\"name\":\"In progress\",\"type\":\"started\"}]"))
                             "id")))
    (assert (equal "s" (jget (task::in-progress-state (issue "[{\"id\":\"s\",\"name\":\"Doing\",\"type\":\"started\"}]")) "id")))
    (assert (null (task::in-progress-state
                   (issue "[{\"id\":\"a\",\"name\":\"A\",\"type\":\"started\"},{\"id\":\"b\",\"name\":\"B\",\"type\":\"started\"}]")))))
  ;; Labels resolve to exactly one team or workspace label.
  (let ((labels (parse-json "[{\"id\":\"w\",\"name\":\"Bug\",\"team\":null},
                              {\"id\":\"o\",\"name\":\"Bug\",\"team\":{\"id\":\"other\"}},
                              {\"id\":\"t1\",\"name\":\"UI\",\"team\":{\"id\":\"bra\"}},
                              {\"id\":\"t2\",\"name\":\"UI\",\"team\":null}]")))
    (assert (equalp #("w") (task::label-ids '("Bug") "bra" labels)))
    (expect-error "Expected one label named UI, found 2" (lambda () (task::label-ids '("UI") "bra" labels)))
    (expect-error "Expected one label named Missing, found 0" (lambda () (task::label-ids '("Missing") "bra" labels))))
  (let ((projects (parse-json "[{\"id\":\"p1\",\"teams\":{\"nodes\":[{\"id\":\"bra\"}]}},
                                {\"id\":\"p2\",\"teams\":{\"nodes\":[{\"id\":\"other\"}]}}]")))
    (assert (equal "p1" (task::project-id "Infra" "bra" projects)))
    (expect-error "Expected one project" (lambda () (task::project-id "Infra" "none" projects))))
  ;; Invalid input fails before any request.
  (expect-error "Issue description" (lambda () (task:create-issue "Title" " ")))
  (expect-error "Label name" (lambda () (task:create-issue "Title" "Text" :labels '(""))))
  (expect-error "Parent issue" (lambda () (task:create-issue "Title" "Text" :parent "")))
  (expect-error "Priority must be" (lambda () (task:create-issue "Title" "Text" :priority 1)))
  (expect-error "Cycle must be" (lambda () (task:create-issue "Title" "Text" :cycle t)))
  (expect-error "Issue identifier" (lambda () (task:start :issue "")))
  ;; Starting a task forwards the caller's profile without touching Linear,
  ;; Git, or Emacs in this test.
  (let* ((task:*repository* (uiop:temporary-directory))
         (names '(sessions:current-profile sessions:check-role linear:issue worktree::git
                  worktree:create sessions:create))
         (originals (mapcar #'fdefinition names))
         (profile "work-lisp-kernel"))
    (unwind-protect
         (progn
           (setf (fdefinition 'sessions:current-profile) (lambda () profile)
                 (fdefinition 'linear:issue)
                 (lambda (id) (mentat-http:obj "identifier" id "title" "Probe"))
                 (fdefinition 'worktree::git) (constantly nil)
                 (fdefinition 'worktree:create)
                 (constantly (mentat-http:obj "directory" "/tmp/probe" "setup" #()))
                 (fdefinition 'sessions:create)
                 (lambda (directory &key parent profile role name prompt)
                   (declare (ignore directory name prompt))
                   (mentat-http:obj "parent_id" parent "profile" profile "role" role))
                 (fdefinition 'sessions:check-role)
                 (lambda (role)
                   (when (equal role "unknown") (error "Unknown role"))
                   role))
           (assert (equal "work-lisp-kernel"
                          (jget (task:start :issue "BRA-1") "session" "profile")))
           (assert (equal "reviewer"
                          (jget (task:start :issue "BRA-1" :role "reviewer")
                                "session" "role")))
           (expect-error "Unknown role" (lambda () (task:start :issue "BRA-1" :role "unknown")))
           (assert (equal "owner" (jget (task:start-child "owner" :issue "BRA-1")
                                        "session" "parent_id")))
           (assert (null (jget (task:start :issue "BRA-1") "session" "parent_id")))
           (setf profile nil
                 (fdefinition 'linear:issue)
                 (lambda (&rest args)
                   (declare (ignore args))
                   (error "Linear must not be called without a profile")))
           (expect-error "Cannot start a task without a configured Mentat profile"
                         (lambda () (task:start :issue "BRA-1"))))
      (mapc (lambda (name function) (setf (fdefinition name) function))
            names originals)))
  (format t "Task skill tests passed.~%"))
