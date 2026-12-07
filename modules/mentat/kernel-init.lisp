;;;; kernel-init.lisp --- Bob's Mentat Lisp kernel settings

(push #p"~/.emacs.d/modules/mentat/lisp-skills/" *skill-roots*)
;; Bradwell's skills are listed only in its repository and worktrees.
(push (list #p"~/dotfiles/bradwell/lisp-skills/"
            :when (within-directory "~/source/gist/bradwell-monorepo/"))
      *skill-roots*)

;; Register the provider before the kernel accepts requests.  START-POLLER
;; runs the polls in its own thread and reuses that thread across reloads.
(handler-case
    (progn (load-skill "github")
           ;; Which events the inbox keeps; any matching rule keeps one.
           ;; Kinds: review-requested team-review-requested assigned
           ;; approved changes-requested commented pr-approved.
           (setf (symbol-value (find-symbol "*SUBSCRIPTIONS*" '#:github))
                 '((:repositories :all :kinds :all)))
           (uiop:symbol-call '#:github '#:start-poller)
           (setf *inbox-refresh-function* (find-symbol "REQUEST-INBOX-REFRESH" '#:github)))
  (error (condition)
    (format *error-output* "~&GitHub inbox poller did not start: ~A~%" condition)))

;; Forward subscribed Slack channels to sessions; idle without subscriptions.
(handler-case
    (progn (load-skill "slack")
           (uiop:symbol-call '#:slack '#:start-poller))
  (error (condition)
    (format *error-output* "~&Slack poller did not start: ~A~%" condition)))

;; Count skill use and stage archives of skills idle for 30 days.
(handler-case
    (progn (load-skill "curator")
           (uiop:symbol-call '#:curator '#:start))
  (error (condition)
    (format *error-output* "~&Skill curator did not start: ~A~%" condition)))
