(asdf:defsystem "disk-recovery"
  :description "Inspect macOS disk pressure and perform explicitly approved, targeted cleanup."
  :depends-on ("mentat-http" "str" "cl-ppcre" (:require "sb-posix"))
  :components ((:file "disk-recovery")))
