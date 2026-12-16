;;;; tests.lisp --- Offline tests for the Slack skill's state and polling

(defpackage #:slack-tests
  (:use #:cl)
  (:import-from #:mentat-http #:jget #:obj #:parse-json)
  (:export #:run-tests))

(in-package #:slack-tests)

(defparameter *alerts* "C0ALERTS1")
(defparameter *deploys* "C0DEPLOY1")

(defun fake-api (histories)
  "Return a fake SLACK::API serving HISTORIES, an alist of channel ID to a
list of message objects, filtered by the oldest argument."
  (lambda (method &rest query)
    (cond ((equal method "auth.test") (obj "ok" t "url" "https://bradwell.slack.com/"))
          ((equal method "conversations.history")
           (let ((oldest (slack::parse-ts (getf query :oldest "0"))))
             (obj "ok" t "has_more" nil
                  "messages" (coerce (remove-if-not
                                      (lambda (m) (> (slack::parse-ts (jget m "ts")) oldest))
                                      (reverse (cdr (assoc (getf query :channel) histories
                                                           :test #'equal))))
                                     'vector))))
          (t (error "Unexpected Slack call ~A." method)))))

(defun message (ts text &rest more)
  (apply #'obj "ts" ts "text" text "user" "U1" more))

(defun call-with-fixture (function)
  (let* ((directory (uiop:subpathname (uiop:temporary-directory)
                                      (format nil "slack-test-~36R/"
                                              (random (expt 36 8) (make-random-state t)))))
         (slack::*state-file* (uiop:subpathname directory "slack.json"))
         (slack::*channel-names* (make-hash-table :test #'equal))
         (slack::*workspace-url* nil)
         (slack::*last-poll* nil)
         (old-api (symbol-function 'slack::api)))
    (setf (gethash *alerts* slack::*channel-names*) "production-alerts"
          (gethash *deploys* slack::*channel-names*) "deployment-notifications")
    (unwind-protect (funcall function)
      (setf (symbol-function 'slack::api) old-api)
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defmacro with-fixture (&body body)
  `(call-with-fixture (lambda () ,@body)))

(defun test-subscriptions ()
  (with-fixture
    (assert (equalp (vector *alerts*) (slack:subscribe "s1" (list (format nil "#~A" *alerts*)))))
    (assert (equalp (vector *alerts* *deploys*) (slack:subscribe "s1" (list *deploys* *alerts*))))
    (slack:subscribe "s2" (list *deploys*))
    ;; State survives a fresh read and is owner-only.
    (assert (equalp #("production-alerts" "deployment-notifications")
                    (jget (slack:subscriptions) "s1")))
    (assert (= #o600 (logand #o777 (sb-posix:stat-mode
                                    (sb-posix:stat (uiop:native-namestring slack::*state-file*))))))
    (assert (equalp (vector *deploys*) (slack:unsubscribe "s1" (list *alerts*))))
    (assert (equalp #() (slack:unsubscribe "s1")))
    (assert (null (jget (slack:subscriptions) "s1")))
    (assert (jget (slack:subscriptions) "s2"))))

(defun test-poll-once ()
  (with-fixture
    (slack:subscribe "s1" (list *alerts*))
    (slack:subscribe "s2" (list *alerts* *deploys*))
    ;; Start both cursors at a known point instead of now.
    (slack::with-state (state)
      (setf (gethash *alerts* (jget state "cursors")) "100.000000"
            (gethash *deploys* (jget state "cursors")) "100.000000"))
    (let ((delivered '())
          (histories (list (list *alerts* (message "90.000001" "old")
                                 (message "101.000001" "first")
                                 (message "102.000001" "joined" "subtype" "channel_join")
                                 (message "103.000001" "second"))
                           (list *deploys* (message "104.000001" "deployed")))))
      (setf (symbol-function 'slack::api) (fake-api histories))
      (let ((slack::*deliver-function* (lambda (session notice) (push (cons session notice) delivered))))
        (assert (= 3 (slack:poll-once)))
        ;; One notice per session, holding only its channels, oldest first.
        (let ((s1 (cdr (assoc "s1" delivered :test #'equal)))
              (s2 (cdr (assoc "s2" delivered :test #'equal))))
          (assert (= 2 (length delivered)))
          (assert (search "2 new messages in #production-alerts" (jget s1 "text")))
          (assert (not (search "deployed" (jget s1 "text"))))
          (assert (< (search "first" (jget s1 "text")) (search "second" (jget s1 "text"))))
          (assert (not (search "joined" (jget s1 "text"))))
          (assert (search "https://bradwell.slack.com/archives/C0ALERTS1/p101000001" (jget s1 "text")))
          (assert (search "deployed" (jget s2 "text"))))
        ;; Cursors advanced, so a second poll delivers nothing.
        (setf delivered '())
        (assert (= 0 (slack:poll-once)))
        (assert (null delivered))
        (assert (equal "103.000001" (jget (slack::read-state) "cursors" *alerts*))))
      ;; A delivery failure leaves the cursors in place for the next poll.
      (push (message "105.000001" "third") (cdr (assoc *alerts* histories :test #'equal)))
      (setf (symbol-function 'slack::api) (fake-api histories))
      (let ((slack::*deliver-function* (lambda (session notice)
                                         (declare (ignore session notice))
                                         (error "queue full"))))
        (assert (null (ignore-errors (slack:poll-once))))
        (assert (equal "103.000001" (jget (slack::read-state) "cursors" *alerts*)))))))

(defun test-message-text ()
  (let ((slack::*max-message-chars* 20))
    (assert (equal "Alert fired
Pod down" (slack::message-text (parse-json "{\"text\":\"Alert fired\",\"attachments\":[{\"text\":\"Pod down\"}]}"))))
    (assert (equal "From blocks" (slack::message-text
                                  (parse-json "{\"text\":\"\",\"blocks\":[{\"type\":\"section\",\"text\":{\"text\":\"From blocks\"}}]}"))))
    (assert (search " […]" (slack::message-text (obj "text" (make-string 30 :initial-element #\x)))))))

(defun test-dm-history ()
  (with-fixture
    (let ((logins '()))
      (setf (gethash "D0DIRECT1" slack::*channel-names*) "D0DIRECT1"
            (symbol-function 'slack::api)
            (let ((api (fake-api (list (list "D0DIRECT1" (message "101.000001" "reply"))))))
              (lambda (method &rest query)
                (push slack::*login* logins)
                (apply api method query))))
      (assert (search "reply" (slack:history "D0DIRECT1" :as-user t)))
      (assert (every (lambda (login) (equal "bob-user" login)) logins)))))

(defun run-tests ()
  (test-subscriptions)
  (test-dm-history)
  (test-poll-once)
  (test-message-text)
  (format t "Slack skill tests passed.~%"))
