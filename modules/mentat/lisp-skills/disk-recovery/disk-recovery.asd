(asdf:defsystem "disk-recovery"
  :description "Use when the Mac is low on disk. Inspect, approved cleanup."
  :depends-on ("mentat-http" "str" "cl-ppcre" (:require "sb-posix"))
  :components ((:file "disk-recovery"))
  :in-order-to ((test-op (test-op "disk-recovery/tests"))))

(asdf:defsystem "disk-recovery/tests"
  :depends-on ("disk-recovery")
  :components ((:file "tests"))
  :perform (test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call :disk-recovery-tests :run-tests)))
