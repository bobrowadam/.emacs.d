;;;; kernel-init.lisp --- Bob's Mentat Lisp kernel settings

(push #p"~/.emacs.d/modules/mentat/lisp-skills/" *skill-roots*)
(push #p"~/dotfiles/bradwell/lisp-skills/" *skill-roots*)

;; Start the GitHub inbox poller in the background.  The kernel loads this
;; file at startup and on every reload; START-POLLER keeps a running poller.
(sb-thread:make-thread
 (lambda ()
   (handler-case
       (progn (load-skill "github")
              ;; Which events the inbox keeps; any matching rule keeps one.
              ;; Kinds: review-requested team-review-requested assigned
              ;; approved changes-requested commented pr-approved.
              (setf (symbol-value (find-symbol "*SUBSCRIPTIONS*" '#:github))
                    '((:repositories :all :kinds :all)))
              (uiop:symbol-call '#:github '#:start-poller))
     (error (condition)
       (format *error-output* "~&GitHub inbox poller did not start: ~A~%" condition))))
 :name "Start GitHub inbox poller")
