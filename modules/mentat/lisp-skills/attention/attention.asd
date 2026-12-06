(defsystem "attention"
  :description "Call Bob's attention to a Mentat session during a confirmed production incident, without taking focus."
  :depends-on ("mentat-emacs" "sessions")
  :components ((:file "attention")))
