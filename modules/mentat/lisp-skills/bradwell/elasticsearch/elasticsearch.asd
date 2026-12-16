(defsystem "elasticsearch"
  :description "Use when reading Bradwell logs. ES|QL, Kibana alert rules."
  :depends-on ("mentat-http" "cl-ppcre" "str")
  :components ((:file "elasticsearch"))
  :in-order-to ((test-op (test-op "elasticsearch/tests"))))

(defsystem "elasticsearch/tests"
  :depends-on ("elasticsearch")
  :components ((:file "tests"))
  :perform (test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call :elasticsearch-tests :run-tests)))
