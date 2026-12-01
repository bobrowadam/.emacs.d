;;;; tests.lisp --- Exercise the private daemon and actual macOS capture

(defpackage #:bmacs-glitch-tests
  (:use #:cl)
  (:export #:run-tests))

(in-package #:bmacs-glitch-tests)

(defun test-mentat-instance ()
  (multiple-value-bind (evaluate stop)
      (bmacs-glitch:mentat-instance (uiop:getcwd) :title "Mentat ERT test")
    (unwind-protect
         (progn
           (assert (string= "(t ns t t below)"
                            (funcall evaluate "(with-selected-frame bmacs-glitch--frame
  (list (featurep 'mentat) window-system
        (frame-parameter nil 'no-accept-focus)
        (frame-parameter nil 'no-focus-on-map)
        (frame-parameter nil 'z-group)))")))
           (uiop:with-temporary-file (:stream stream :pathname file :type "el")
             (write-string "(ert-deftest glitch-test-pass () (should (display-graphic-p)))
(ert-deftest glitch-test-skip () (skip-unless nil))
(ert-deftest glitch-test-fail () (should nil))
(ert-deftest glitch-test-hang () (let ((inhibit-quit t)) (while t)))" stream)
             (finish-output stream)
             (let ((results (bmacs-glitch:run-ert
                             evaluate (list file)
                             '("glitch-test-pass" "glitch-test-skip" "glitch-test-fail"
                               "glitch-test-hang" "glitch-test-pass") :timeout 2)))
               (assert (equal '(:passed :skipped :failed :timeout)
                              (mapcar (lambda (result) (getf result :status)) results))
                       () "Unexpected graphical ERT results: ~S" results)))
           (assert (handler-case (progn (funcall evaluate "(emacs-pid)") nil)
                     (error () t))))
      (funcall stop))))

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
  (test-mentat-instance)
  (format t "Isolated Bmacs and window capture tests passed.~%"))
