(defsystem "pi-update"
  :description "Use when updating Pi. Smoke-test, then align deps."
  :depends-on ("mentat-http")
  :components ((:file "pi-update")
               (:file "smoke" :depends-on ("pi-update"))))
