;;;; tests.lisp --- Offline tests for disk-recovery's cleanup planning
;;;; These tests build plans only; nothing here runs a deletion.

(defpackage #:disk-recovery-tests
  (:use #:cl)
  (:import-from #:mentat-http #:obj)
  (:export #:run-tests))

(in-package #:disk-recovery-tests)

(defun check (expected actual)
  (assert (equalp expected actual) () "Expected ~S, got ~S." expected actual))

(defun expect-error (message thunk)
  (let ((condition (handler-case (progn (funcall thunk) nil) (error (condition) condition))))
    (assert (and condition (search message (princ-to-string condition)))
            (condition) "Expected an error containing ~S, got ~S." message condition)))

(defmacro with-scratch ((root) &body body)
  `(let ((,root (uiop:native-namestring
                 (uiop:ensure-directory-pathname
                  (uiop:tmpize-pathname (uiop:subpathname (uiop:temporary-directory) "disk-recovery-test"))))))
     (unwind-protect
          (progn (uiop:delete-file-if-exists (string-right-trim "/" ,root))
                 (ensure-directories-exist ,root)
                 ,@body)
       (uiop:delete-directory-tree (pathname ,root) :validate t :if-does-not-exist :ignore))))

(defun touch (path &optional (mode #o644))
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede) (write-line "x" out))
  (sb-posix:chmod path mode)
  path)

(defun test-parsing ()
  (check 1234 (disk-recovery::free-kib
               (obj "exit_code" 0 "stdout" (format nil "Filesystem 1024-blocks Used Available Capacity Mounted~%/dev/disk3s5 9999 8000 1234 87% /System/Volumes/Data"))))
  (check nil (disk-recovery::free-kib (obj "exit_code" 1 "stdout" "")))
  (let ((sizes (disk-recovery::directory-kib
                (obj "exit_code" 0 "stdout" (format nil "120~C/a/b~%7~C/c d/e~%du: unreadable" #\Tab #\Tab)))))
    (check 120 (mentat-http:jget sizes "/a/b"))
    (check 7 (mentat-http:jget sizes "/c d/e"))))

(defun test-runtime-paths ()
  ;; Everything but the verified release binary goes; an unverified app
  ;; link refuses cleanup instead of guessing.
  (with-scratch (root)
    (let* ((target (concatenate 'string root "target/"))
           (binary (touch (concatenate 'string target "release/neomacs") #o755))
           (app (concatenate 'string root "Neomacs.app-bin"))
           (dev-app (concatenate 'string root "missing-dev-app")))
      (touch (concatenate 'string target "release/neomacs.d"))
      (touch (concatenate 'string target "debug/old"))
      (touch (concatenate 'string target ".fingerprint"))
      (expect-error "cannot be verified" (lambda () (disk-recovery::runtime-paths target app dev-app)))
      (sb-posix:symlink binary app)
      (check (sort (list (concatenate 'string target "debug")
                         (concatenate 'string target ".fingerprint")
                         (concatenate 'string target "release/neomacs.d"))
                   #'string<)
             (sort (disk-recovery::runtime-paths target app dev-app) #'string<))
      ;; A Dev app pointing somewhere unverified refuses cleanup.
      (sb-posix:symlink binary dev-app)
      (expect-error "Dev app" (lambda () (disk-recovery::runtime-paths target app dev-app))))))

(defun test-diagnostic-plan ()
  ;; Only old, inactive capture files in the capture directory are selected.
  (with-scratch (root)
    (let* ((active (concatenate 'string root "mentat-diagnostic-v1-active.jsonl"))
           (step (first (disk-recovery::recovery-plan
                         '(:mentat-diagnostics) (obj "directory" root "active" (vector active)) nil))))
      (check :mentat-diagnostics (first step))
      (check (list "find" (string-right-trim "/" root) "-maxdepth" "1" "-type" "f"
                   "-name" "mentat-diagnostic-v1-*.jsonl" "-mmin" "+2880"
                   "!" "-path" active "-delete")
             (third step))))
  (expect-error "unavailable"
                (lambda () (disk-recovery::recovery-plan
                            '(:mentat-diagnostics) (obj "directory" "/nonexistent/diag/" "active" #()) nil))))

(defun test-validation ()
  ;; Bad requests fail before any inspection or cleanup.
  (dolist (model '("../etc" "Org/Repo/extra" "-x/y" nil))
    (expect-error "Org/Repo" (lambda () (disk-recovery::model-path model))))
  (expect-error "distinct" (lambda () (disk-recovery:recover '(:mentat-diagnostics :mentat-diagnostics))))
  (expect-error "distinct" (lambda () (disk-recovery:recover '(:home-directory))))
  (expect-error "distinct" (lambda () (disk-recovery:recover '())))
  (expect-error "MODEL is required" (lambda () (disk-recovery:recover '(:huggingface-model))))
  (expect-error "MODEL is required" (lambda () (disk-recovery:recover '(:minikube-cache) :model "a/b"))))

(defun run-tests ()
  (test-parsing)
  (test-runtime-paths)
  (test-diagnostic-plan)
  (test-validation)
  :passed)
