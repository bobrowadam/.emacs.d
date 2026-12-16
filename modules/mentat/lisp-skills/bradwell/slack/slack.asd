(defsystem "slack"
  :description "Use when watching Bradwell Slack. Relay alerts to sessions."
  :depends-on ("mentat-http" "str" "cl-ppcre" "sb-posix")
  :components ((:file "slack"))
  :in-order-to ((test-op (test-op "slack/tests"))))

(defsystem "slack/tests"
  :depends-on ("slack")
  :components ((:file "tests"))
  :perform (test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call :slack-tests :run-tests)))
