(defsystem "design-pages"
  :description "Use to show Bob a design as HTML he can comment on."
  :depends-on ("hunchentoot" "com.inuoe.jzon" "alexandria")
  :components ((:file "design-pages"))
  :in-order-to ((test-op (test-op "design-pages/tests"))))

(defsystem "design-pages/tests"
  :depends-on ("design-pages" "drakma")
  :components ((:file "tests"))
  :perform (test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call :design-pages-tests :run-tests)))
