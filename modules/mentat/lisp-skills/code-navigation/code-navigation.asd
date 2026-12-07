(asdf:defsystem "code-navigation"
  :description "Query the per-worktree CodeGraph index and its freshness."
  :depends-on ("mentat-http")
  :components ((:file "code-navigation")))
