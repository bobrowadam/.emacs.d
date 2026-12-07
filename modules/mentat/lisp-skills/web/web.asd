(defsystem "web"
  :description "Search the web (Exa, OpenAI) and read pages (Jina)."
  :depends-on ("mentat-http" "cl-ppcre" "str")
  :components ((:file "web")))
