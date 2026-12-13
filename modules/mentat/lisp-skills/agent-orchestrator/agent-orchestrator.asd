(defsystem "agent-orchestrator"
  :description "Use when orchestrating sessions. Dispatch, report status."
  :depends-on ("sessions" "com.inuoe.jzon")
  :components ((:file "agent-orchestrator")))
