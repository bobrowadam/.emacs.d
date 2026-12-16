(asdf:defsystem "bradwell-dev"
  :description "Use when running Bradwell or its tests locally. Dev, pytest."
  :depends-on ("mentat-http" "str" "cl-ppcre" (:require "sb-posix"))
  :components ((:file "bradwell-dev"))
  :in-order-to ((asdf:test-op (asdf:test-op "bradwell-dev/tests"))))

(asdf:defsystem "bradwell-dev/tests"
  :depends-on ("bradwell-dev")
  :components ((:file "tests"))
  :perform (asdf:test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call :bradwell-dev-tests :run-tests)))
