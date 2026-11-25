(defsystem "github"
  :description "Inspect GitHub with gh, write PR descriptions, and submit explicitly approved inline reviews."
  :depends-on ("mentat-http" "str")
  :components ((:file "github")))
