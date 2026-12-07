;;;; tests.lisp --- Offline tests for attention's alert throttle

(defpackage #:attention-tests
  (:use #:cl)
  (:export #:run-tests))

(in-package #:attention-tests)

(defun check (expected actual)
  (assert (equalp expected actual) () "Expected ~S, got ~S." expected actual))

(defun test-throttle ()
  ;; One alert per session per quiet period; other sessions are independent,
  ;; and an unreachable inbox falls back to a notification with sound.
  (let* ((names '(sessions:claim sessions:show mentat-emacs:deliver-inbox attention::notify))
         (saved (mapcar (lambda (name) (cons name (fdefinition name))) names))
         (delivered 0) (notices '()) (inbox-fails nil)
         (attention::*last-alerts* (make-hash-table :test 'equal))
         (attention:*quiet-period* 900)
         (*error-output* (make-broadcast-stream)))
    (unwind-protect
         (progn
           (setf (fdefinition 'sessions:claim) (constantly t)
                 (fdefinition 'sessions:show) (constantly t)
                 (fdefinition 'mentat-emacs:deliver-inbox)
                 (lambda (items)
                   (declare (ignore items))
                   (when inbox-fails (error "Emacs is closed."))
                   (incf delivered))
                 (fdefinition 'attention::notify)
                 (lambda (title message &key sound)
                   (declare (ignore title message))
                   (push sound notices)))
           (check :sent (attention:urgent "s1" "down"))
           (check :quiet (attention:urgent "s1" "still down"))
           (check 1 delivered)
           (setf inbox-fails t)
           (check :sent (attention:urgent "s2" "down"))
           (check '(t nil) notices)
           ;; Once the quiet period has passed, the session alerts again.
           (setf (gethash "s1" attention::*last-alerts*) (- (get-universal-time) 901))
           (check :sent (attention:urgent "s1" "down again"))
           (check 3 (length notices)))
      (loop for (name . function) in saved do (setf (fdefinition name) function)))))

(defun run-tests ()
  (test-throttle)
  :passed)
