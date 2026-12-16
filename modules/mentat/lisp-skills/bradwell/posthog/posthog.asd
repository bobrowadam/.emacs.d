(defsystem "posthog"
  :description "Use when analyzing Bradwell PostHog. HogQL, replays, flags."
  :depends-on ("mentat-http" "cl-ppcre" "str")
  :components ((:file "posthog"))
  :in-order-to ((test-op (test-op "posthog/tests"))))

(defsystem "posthog/tests"
  :depends-on ("posthog")
  :components ((:file "tests"))
  :perform (test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call :posthog-tests :run)))
