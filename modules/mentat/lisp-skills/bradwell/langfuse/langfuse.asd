(defsystem "langfuse"
  :description "Use when debugging Bradwell LLM runs. Read Langfuse traces."
  :depends-on ("mentat-http" "cl-ppcre" "local-time" "str")
  :components ((:file "langfuse"))
  :in-order-to ((test-op (test-op "langfuse/tests"))))

(defsystem "langfuse/tests"
  :depends-on ("langfuse")
  :components ((:file "tests"))
  :perform (test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call :langfuse-tests :run-tests)))
