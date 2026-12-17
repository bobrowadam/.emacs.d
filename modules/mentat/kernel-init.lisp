;;;; kernel-init.lisp --- Bob's Mentat Lisp kernel settings

(push #p"~/.emacs.d/modules/mentat/lisp-skills/" *skill-roots*)
;; Bradwell's skills are listed only in its repository and worktrees.
(push (list #p"~/.emacs.d/modules/mentat/lisp-skills/bradwell/"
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

;; Memory writes wait for Bob's /memory approval; skill lessons apply on their own.
(handler-case
    (progn (load-skill "pending-writes")
           (setf (symbol-value (find-symbol "*REQUIRE-APPROVAL*" '#:pending-writes)) '("memory")))
  (error (condition)
    (format *error-output* "~&Memory approval was not set: ~A~%" condition)))

;; Count skill use and archive skills idle for 30 days.  The curator
;; depends on skill-authoring, which LOAD-SKILL must register first.
(handler-case
    (progn (load-skill "skill-authoring")
           (load-skill "curator")
           (uiop:symbol-call '#:curator '#:start))
  (error (condition)
    (format *error-output* "~&Skill curator did not start: ~A~%" condition)))

;; Watch only my primary Bmacs server, even before a session attaches.
(handler-case
    (progn (load-skill "emacs-watchdog")
           (uiop:symbol-call '#:emacs-watchdog '#:start
                             (merge-pathnames (format nil "emacs~D/bmacs" (sb-posix:getuid))
                                              (uiop:temporary-directory))))
  (error (condition)
    (format *error-output* "~&Emacs watchdog did not start: ~A~%" condition)))

(load-skill "session-index")

(session-index:configure (* 512 1024 1024))
