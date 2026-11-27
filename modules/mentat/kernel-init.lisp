;;;; kernel-init.lisp --- Bob's Mentat Lisp kernel settings

(push #p"~/.emacs.d/modules/mentat/lisp-skills/" *skill-roots*)
(push #p"~/dotfiles/bradwell/lisp-skills/" *skill-roots*)

;; Start the GitHub inbox poller in the background.  The kernel loads this
;; file at startup and on every reload; START-POLLER keeps a running poller.
(sb-thread:make-thread
 (lambda ()
   (handler-case
       (progn
         (sb-thread:with-recursive-lock (mentat-kernel::*asdf-lock*)
           (asdf:load-asd #p"~/.emacs.d/modules/mentat/lisp-skills/github/github.asd"))
         (mentat-kernel::load-system "github")
         (uiop:symbol-call '#:github '#:start-poller))
     (error (condition)
       (format *error-output* "~&GitHub inbox poller did not start: ~A~%" condition))))
 :name "Start GitHub inbox poller")
