(defsystem "worktree"
  :description "Use for Git worktrees. Create, review checkouts, clean up."
  :depends-on ("mentat-http" "mentat-emacs" "sessions" "str" "sb-posix")
  :components ((:file "worktree")
               (:file "finish" :depends-on ("worktree")))
  :in-order-to ((test-op (test-op "worktree/tests"))))

(defsystem "worktree/tests"
  :depends-on ("worktree")
  :components ((:file "tests"))
  :perform (test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call :worktree-tests :run-tests)))
