(asdf:defsystem "code-navigation"
  :description "Use when text search can't find code. Query CodeGraph."
  :depends-on ("mentat-http")
  :components ((:file "code-navigation")))
