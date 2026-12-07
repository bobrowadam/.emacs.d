(defsystem "attention"
  :description "Use when a confirmed incident needs Bob's attention."
  :depends-on ("mentat-emacs" "sessions")
  :components ((:file "attention"))
  :in-order-to ((test-op (test-op "attention/tests"))))

(defsystem "attention/tests"
  :depends-on ("attention")
  :components ((:file "tests"))
  :perform (test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call :attention-tests :run-tests)))
