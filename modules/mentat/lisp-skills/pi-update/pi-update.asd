(defsystem "pi-update"
  :description "Update Pi and align Mentat's dependencies safely."
  :depends-on ("mentat-http")
  :components ((:file "pi-update")
               (:file "smoke" :depends-on ("pi-update"))))
