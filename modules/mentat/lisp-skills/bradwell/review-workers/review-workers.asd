(defsystem "review-workers"
  :description "Use when a PR review is large. Fan out read-only workers."
  :depends-on ("mentat-http" "cl-ppcre" "alexandria" "worktree" "sessions")
  :components ((:file "review-workers"))
  :in-order-to ((test-op (test-op "review-workers/tests"))))

(defsystem "review-workers/tests"
  :depends-on ("review-workers")
  :components ((:file "tests"))
  :perform (test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call :review-workers-tests :run-tests)))
