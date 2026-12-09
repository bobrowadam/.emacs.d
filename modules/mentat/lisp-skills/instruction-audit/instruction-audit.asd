(defsystem "instruction-audit"
  :description "Use when auditing agent instructions. Stale, conflicting."
  :depends-on ("skill-authoring" "cl-ppcre")
  :components ((:file "instruction-audit")))
