(defsystem "web"
  :description "Search the web with Exa, read public pages through Jina and ask OpenAI's hosted web search, keeping results in the kernel."
  :depends-on ("mentat-http" "cl-ppcre" "str")
  :components ((:file "web")))
