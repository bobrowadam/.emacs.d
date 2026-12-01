;;;; tests.lisp --- Exercise the private daemon and actual macOS capture

(defpackage #:bmacs-glitch-tests
  (:use #:cl)
  (:export #:run-tests))

(in-package #:bmacs-glitch-tests)

(defun run-tests ()
  (uiop:with-temporary-file (:pathname image :type "png")
    (multiple-value-bind (evaluate stop) (bmacs-glitch:isolated-bmacs :socket "test-daemon")
      (unwind-protect
           (progn
             (assert (string= (funcall evaluate "(+ 19 23)") "42"))
             (assert (string= (funcall evaluate "
(let ((target (make-frame '((window-system . ns) (name . \"Target [test]\")
                            (width . 32) (height . 12) (left . 80) (top . 80)))))
  (make-frame '((window-system . ns) (name . \"Cover\")
                (width . 32) (height . 12) (left . 80) (top . 80)))
  (mapcar (lambda (key) (frame-parameter target key))
          '(no-accept-focus no-focus-on-map z-group)))")
                              "(t t below)"))
             (funcall evaluate "(progn
  (defvar capture-test-redisplayed nil)
  (advice-add 'redisplay :before (lambda (&rest _) (setq capture-test-redisplayed t))))")
             (with-open-file (stream image :direction :output :if-exists :supersede)
               (write-line "old screenshot" stream))
             (assert (equal image (bmacs-glitch:capture-frame "Target [test]" image)))
             (assert (string= (funcall evaluate "capture-test-redisplayed") "t"))
             (with-open-file (stream image :element-type '(unsigned-byte 8))
               (let ((bytes (make-array 8 :element-type '(unsigned-byte 8))))
                 (assert (= 8 (read-sequence bytes stream)))
                 (assert (equalp bytes #(137 80 78 71 13 10 26 10)))
                 (assert (> (file-length stream) 8)))))
        (funcall stop))
      (funcall stop)
      (assert (handler-case (progn (funcall evaluate "(emacs-pid)") nil)
                (error () t)))))
  (format t "Isolated Bmacs and window capture tests passed.~%"))
