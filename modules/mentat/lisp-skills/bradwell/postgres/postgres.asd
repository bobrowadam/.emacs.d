(defsystem "postgres"
  :description "Use when querying Bradwell Postgres. Bounded reads, DML."
  :depends-on ("mentat-http" "cl-ppcre" "str" "sb-bsd-sockets" "sb-posix")
  :components ((:file "postgres"))
  :in-order-to ((test-op (test-op "postgres/tests"))))

(defsystem "postgres/tests"
  :depends-on ("postgres")
  :components ((:file "tests"))
  :perform (test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call :bradwell-postgres-tests :run-tests)))
