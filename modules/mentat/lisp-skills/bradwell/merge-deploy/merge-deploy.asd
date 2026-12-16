(defsystem "merge-deploy"
  :description "Use when merging a Bradwell PR. Submit, watch deployment."
  :depends-on ("mentat-http" "cl-ppcre" "elasticsearch")
  :components ((:file "merge-deploy"))
  :in-order-to ((test-op (test-op "merge-deploy/tests"))))

(defsystem "merge-deploy/tests"
  :depends-on ("merge-deploy")
  :components ((:file "tests"))
  :perform (test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call :merge-deploy-tests :run)))
