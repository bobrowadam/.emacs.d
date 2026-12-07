(defsystem "web"
  :description "Use when researching online. Search, read, cited answers."
  :depends-on ("mentat-http" "cl-ppcre" "str")
  :components ((:file "web"))
  :in-order-to ((test-op (test-op "web/tests"))))

(defsystem "web/tests"
  :depends-on ("web")
  :components ((:file "tests"))
  :perform (test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call :web-tests :run-tests)))
