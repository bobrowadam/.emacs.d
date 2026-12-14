;;;; attention.lisp --- Call Bob's attention to a session during an incident

(defpackage #:attention
  (:use #:cl)
  (:export #:urgent #:*quiet-period*)
  (:documentation "Call Bob's attention to a Mentat session during a confirmed production incident.

  (attention:urgent session-id \"Prod 5xx at 40% since 11:42; files-service down\")

URGENT adds an urgent item to the Mentat inbox, which plays the urgent
sound, shows a macOS notification, and shows the session in a window beside
Bob's.  It never selects the session, raises Emacs or replaces Bob's
buffer, so his typing stays where it is.  If Emacs cannot be reached, the
notification plays a sound instead.

Use it only for confirmed customer impact: an outage, sustained 5xx
errors, or a failed prod deploy that leaves something broken.  Never for a
single blip, a warning, or a failure that has already recovered.  Repeat
calls for the same session within *QUIET-PERIOD* seconds do nothing and
return :QUIET.  Each call is logged to the kernel's error output.

Pass the calling session's own ID.  The kernel is shared by every
session, so (uiop:getenv \"PI_SESSION_ID\") in it returns NIL; read the ID
with echo $PI_SESSION_ID through the session's bash tool instead.  Give
rates in MESSAGE as failures out of all requests in the window, such as
\"9 of 23 failed\", not failures against successes."))

(in-package #:attention)

(defvar *quiet-period* 900
  "Seconds after an alert during which more alerts for the same session do nothing.")

(defvar *last-alerts* (make-hash-table :test 'equal)
  "Session ID to the universal time of its last alert.")

(defun notify (title message &key sound)
  "Show a macOS notification with TITLE and MESSAGE, with a sound if SOUND."
  (uiop:run-program
   (list "osascript"
         "-e" "on run argv"
         "-e" (if sound
                  "display notification (item 2 of argv) with title (item 1 of argv) sound name \"Sosumi\""
                  "display notification (item 2 of argv) with title (item 1 of argv)")
         "-e" "end run"
         title message)
   :ignore-error-status t))

(defun urgent (session-id message)
  "Call Bob's attention to SESSION-ID with MESSAGE, a one-line incident summary.
Return :SENT, or :QUIET within *QUIET-PERIOD* of the session's last alert."
  (check-type session-id string)
  (check-type message string)
  (let ((now (get-universal-time))
        (last (gethash session-id *last-alerts*)))
    (when (and last (< (- now last) *quiet-period*))
      (format *error-output* "~&attention: quiet for ~A: ~A~%" session-id message)
      (return-from urgent :quiet))
    (setf (gethash session-id *last-alerts*) now)
    (format *error-output* "~&attention: urgent for ~A: ~A~%" session-id message)
    (let* ((subject (format nil "mentat-session:~A" session-id))
           (inbox-ok
             (handler-case
                 (progn
                   (sessions:claim session-id subject)
                   (mentat-emacs:deliver-inbox
                    (list (list :id (format nil "attention:~A:~D" session-id now)
                                :title message :source "On Call" :kind "incident"
                                :urgent t :subjects (list subject))))
                   t)
               (error (condition)
                 (format *error-output* "~&attention: inbox failed: ~A~%" condition)
                 nil))))
      (notify "Production incident" message :sound (not inbox-ok))
      (handler-case (sessions:show session-id)
        (error (condition)
          (format *error-output* "~&attention: show failed: ~A~%" condition))))
    :sent))
