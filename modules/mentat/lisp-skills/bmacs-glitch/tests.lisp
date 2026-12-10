;;;; tests.lisp --- Exercise the private daemon and actual macOS capture

(defpackage #:bmacs-glitch-tests
  (:use #:cl)
  (:export #:run-tests))

(in-package #:bmacs-glitch-tests)

(defun test-rpc-fixture (evaluate)
  (let ((directory (uiop:ensure-directory-pathname
                    (sb-posix:mkdtemp "/tmp/mentat-rpc-fixture-XXXXXX")))
        (rendered "(with-selected-frame bmacs-glitch--frame
  (with-current-buffer (window-buffer (selected-window))
    (and (display-graphic-p) (derived-mode-p 'mentat-buffer-mode)
         (save-excursion
           (goto-char (point-min))
           (search-forward \"A fixture café.\" nil t))
         t)))"))
    (unwind-protect
         (let* ((capture (bmacs-glitch:capture-rpc-fixture
                          evaluate
                          '("{\"type\":\"agent_start\"}"
                            "{\"type\":\"message_end\",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"**A fixture café.**\"}]}}"
                            "{\"type\":\"agent_settled\"}")
                          directory))
                (records (uiop:read-file-string capture)))
           (assert (search "\"record-type\":\"rpc\"" records))
           (assert (search "\"rpc-sequence\":" records))
           (assert (string= "t" (funcall evaluate rendered)))
           (assert (string= "t"
                            (funcall evaluate
                                     (format nil "(with-selected-frame bmacs-glitch--frame
  (funcall-interactively #'mentat-diagnostic-replay-capture ~S)
  (redisplay t)
  (string-prefix-p \"*Mentat Replay: \" (buffer-name (window-buffer))))"
                                             (uiop:native-namestring capture)))))
           (assert (string= "t" (funcall evaluate rendered))))
      (uiop:delete-directory-tree directory :validate t))))

(defun test-replay-history (evaluate)
  (uiop:with-temporary-file (:stream stream :pathname file :type "jsonl"
                            :external-format :utf-8)
    (write-line "{\"type\":\"session\",\"id\":\"s\"}" stream)
    (write-line "{\"type\":\"message\",\"id\":\"a\",\"parentId\":null,\"message\":{\"role\":\"user\",\"content\":\"Dropped.\"}}" stream)
    (write-line "{\"type\":\"message\",\"id\":\"b\",\"parentId\":\"a\",\"message\":{\"role\":\"user\",\"content\":\"Saved question\"}}" stream)
    (write-line "{\"type\":\"message\",\"id\":\"c\",\"parentId\":\"b\",\"message\":{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"A saved café.\"}]}}" stream)
    (finish-output stream)
    (assert (= 2 (bmacs-glitch:replay-history evaluate file :start 3)))
    (assert (string= "(t nil)"
                     (funcall evaluate "(with-selected-frame bmacs-glitch--frame
  (with-current-buffer (window-buffer (selected-window))
    (list (and (string-search \"A saved café.\" (buffer-string)) t)
          (and (string-search \"Dropped.\" (buffer-string)) t))))")))))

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
           (assert (string= "(nil nil nil)"
                            (funcall evaluate "(list mentat-waiting-sound
      mentat-error-sound mentat-inbox-urgent-sound)"))
                   () "An isolated Mentat instance can play notification sounds.")
           (assert (string= "t" (funcall evaluate
                       "(file-in-directory-p mentat-registry-file \"/tmp/\")"))
                   () "Mentat is not using a disposable session registry.")
           (test-rpc-fixture evaluate)
           (test-replay-history evaluate)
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
