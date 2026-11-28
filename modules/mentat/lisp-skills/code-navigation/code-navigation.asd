(asdf:defsystem "code-navigation"
  :description "Query the local per-worktree CodeGraph index and inspect freshness."
  :depends-on ("mentat-http")
  :components ((:file "code-navigation")))
