(defsystem "bmacs-glitch"
  :description "Use when checking Bmacs or Mentat UI, glitches or crashes."
  :serial t
  :components ((:file "bmacs-glitch") (:file "isolated"))
  :in-order-to ((test-op (test-op "bmacs-glitch/tests"))))

(defsystem "bmacs-glitch/tests"
  :depends-on ("bmacs-glitch")
  :components ((:file "tests"))
  :perform (test-op (operation system)
             (uiop:symbol-call :bmacs-glitch-tests :run-tests)))
