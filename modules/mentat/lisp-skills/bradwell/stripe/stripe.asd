(asdf:defsystem "stripe"
  :description "Use when debugging Bradwell payments. Read-only Stripe."
  :depends-on ("mentat-http" "cl-ppcre")
  :components ((:file "stripe")))
