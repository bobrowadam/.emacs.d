(defsystem "linear"
  :description "Use when reading Bradwell Linear issues. Update on approval."
  :depends-on ("mentat-http" "str" (:require "sb-posix"))
  :components ((:file "linear"))
  :in-order-to ((test-op (test-op "linear/tests"))))

(defsystem "linear/tests"
  :depends-on ("linear")
  :components ((:file "tests"))
  :perform (test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call :bradwell-linear-tests :run-tests)))
