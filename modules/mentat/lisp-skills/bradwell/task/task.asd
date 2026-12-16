(defsystem "task"
  :description "Use when starting a Bradwell task. Linear issue to worktree."
  :depends-on ("linear" "worktree" "mentat-emacs" "sessions" "str" "sb-posix")
  :components ((:file "task"))
  :in-order-to ((test-op (test-op "task/tests"))))

(defsystem "task/tests"
  :depends-on ("task")
  :components ((:file "tests"))
  :perform (test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call :bradwell-task-tests :run-tests)))
