(asdf:defsystem "disk-recovery"
  :description "Use when the Mac is low on disk. Inspect, approved cleanup."
  :depends-on ("mentat-http" "str" "cl-ppcre" (:require "sb-posix"))
  :components ((:file "disk-recovery")))
