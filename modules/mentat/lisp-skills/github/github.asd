(defsystem "github"
  :description "Use for GitHub and reviews: PRs, CI, findings, inbox."
  :depends-on ("mentat-http" "mentat-emacs" "str" "cl-ppcre" "sb-posix")
  :components ((:file "github")
               (:file "review" :depends-on ("github"))
               (:file "inbox" :depends-on ("github"))
               (:file "watch" :depends-on ("github")))
  :in-order-to ((test-op (test-op "github/tests"))))

(defsystem "github/tests"
  :depends-on ("github")
  :components ((:file "tests"))
  :perform (test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call :github-tests :run-tests)))
