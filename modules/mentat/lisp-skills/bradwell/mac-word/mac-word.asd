(asdf:defsystem "mac-word"
  :description "Use when driving Mac Word. Prepare and verify documents."
  :depends-on ("cl-ppcre" "usocket")
  :components ((:file "mac-word")))
