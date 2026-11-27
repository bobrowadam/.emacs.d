(defsystem "github"
  :description "Inspect GitHub with gh, write PR descriptions, submit explicitly approved inline reviews, and read the GitHub inbox of review requests, assignments and reviews."
  :depends-on ("mentat-http" "mentat-emacs" "str" "sb-posix")
  :components ((:file "github") (:file "inbox" :depends-on ("github")))
  :in-order-to ((test-op (test-op "github/tests"))))

(defsystem "github/tests"
  :depends-on ("github")
  :components ((:file "tests"))
  :perform (test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call :github-tests :run-tests)))
