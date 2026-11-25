(defsystem "web"
  :description "Search the web with Exa and read public pages through Jina, keeping page text in the kernel."
  :depends-on ("mentat-http" "cl-ppcre" "str")
  :components ((:file "web")))
