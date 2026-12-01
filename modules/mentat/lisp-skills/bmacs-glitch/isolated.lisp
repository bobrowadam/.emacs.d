;;;; isolated.lisp --- Run and capture non-focusing Bmacs frames

(in-package #:bmacs-glitch)

;;; Entries are (PROCESS . EVALUATE) so CAPTURE-FRAME can redraw the owner.
(defvar *isolated-processes* nil)
(defvar *isolated-processes-lock* (sb-thread:make-mutex :name "isolated Bmacs"))

(defun bmacs-command (relative-path)
  (uiop:native-namestring
   (merge-pathnames (concatenate 'string "Applications/Bmacs.app/Contents/MacOS/" relative-path)
                    (user-homedir-pathname))))

(defun checked-command (command)
  (multiple-value-bind (output errors status) (mentat-kernel:run-command command)
    (unless (eql status 0)
      (error "~A exited with status ~D: ~A~A" (first command) status output errors))
    (string-right-trim '(#\Newline #\Return) output)))

(defun isolated-bmacs (&key (socket "server"))
  "Start a separate installed Bmacs and return two functions: EVAL and STOP.
EVAL takes an Elisp string and returns its printed result. Call STOP with no
arguments to kill and reap this daemon, even if the experiment fails.
SOCKET is a basename of up to 48 letters, digits, hyphens, or underscores.
The socket is always inside a new private directory. New frames default to
no-accept-focus, no-focus-on-map, and z-group below."
  (unless (and (stringp socket) (<= 1 (length socket) 48)
               (every (lambda (char) (find char "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-_")) socket))
    (error "Expected a socket basename of 1–48 letters, digits, hyphens, or underscores."))
  (let (directory address process ready)
    (labels ((evaluate (form)
               (check-type form string)
               (unless (and process (uiop:process-alive-p process))
                 (error "The isolated Bmacs is not running."))
               (checked-command
                (list (bmacs-command "bin/emacsclient") "--alternate-editor=/usr/bin/false"
                      "--socket-name" address "--eval" form)))
             (stop ()
               (sb-sys:without-interrupts
                 (sb-thread:with-mutex (*isolated-processes-lock*)
                   (when process
                     (setf *isolated-processes* (remove process *isolated-processes* :key #'car))
                     (when (uiop:process-alive-p process)
                       (uiop:terminate-process process :urgent t))
                     (uiop:wait-process process)
                     (setf process nil))
                   (when directory
                     (uiop:delete-directory-tree directory :validate t)
                     (setf directory nil))))))
      (sb-sys:without-interrupts
        (unwind-protect
             (progn
               (setf directory (uiop:ensure-directory-pathname (sb-posix:mkdtemp "/tmp/mentat-bmacs-XXXXXX"))
                     address (uiop:native-namestring (merge-pathnames socket directory)))
               (let ((log (merge-pathnames "daemon.log" directory)))
                 (setf process
                       (uiop:launch-program
                        (list (bmacs-command "Emacs") "-Q" (concatenate 'string "--fg-daemon=" address))
                        :input #p"/dev/null" :output log :error-output :output))
                 (sb-sys:with-local-interrupts
                   (handler-case
                       (sb-ext:with-timeout 15
                         (loop until (probe-file address)
                               do (unless (uiop:process-alive-p process)
                                    (error "The daemon exited before opening its socket."))
                                  (sleep 0.1))
                         (evaluate "(setq default-frame-alist
                                (append '((no-accept-focus . t) (no-focus-on-map . t) (z-group . below))
                                        default-frame-alist))"))
                     (error (condition)
                       (error "Isolated Bmacs did not start: ~A~@[~%~A~]" condition
                              (and (probe-file log) (uiop:read-file-string log)))))))
               (sb-thread:with-mutex (*isolated-processes-lock*)
                 (push (cons process #'evaluate) *isolated-processes*))
               (setf ready t)
               (values #'evaluate #'stop))
          (unless ready (stop)))))))

(defparameter *window-number-script* "
ObjC.import('CoreGraphics');
ObjC.import('Foundation');
function run([title, ...pids]) {
  const info = ObjC.castRefToObject($.CGWindowListCopyWindowInfo($.kCGWindowListOptionAll, 0));
  const matches = [];
  for (let i = 0; i < info.count; i++) {
    const w = info.objectAtIndex(i);
    const pid = String(ObjC.unwrap(w.objectForKey('kCGWindowOwnerPID')));
    if (pids.includes(pid) && ObjC.unwrap(w.objectForKey('kCGWindowName')) === title) {
      matches.push(pid + ':' + ObjC.unwrap(w.objectForKey('kCGWindowNumber')));
    }
  }
  return matches.join(' ');
}")

(defun capture-frame (title path)
  "Capture the exact TITLE of an isolated Bmacs frame to PATH and return it.
Force redisplay in the owning daemon before capturing. The frame can be
covered by other windows. Signal an error unless exactly one window matches,
or if the new screenshot is still missing or empty five seconds after the
capture command exits."
  (check-type title string)
  (let ((daemons (sb-thread:with-mutex (*isolated-processes-lock*)
                   (loop for (process . evaluate) in *isolated-processes*
                         when (uiop:process-alive-p process)
                           collect (cons (princ-to-string (uiop:process-info-pid process)) evaluate))))
        (target (uiop:ensure-absolute-pathname path (mentat-kernel:session-directory))))
    (unless daemons (error "No isolated Bmacs is running."))
    (let* ((result (checked-command
                    (list* "/usr/bin/osascript" "-l" "JavaScript" "-e" *window-number-script*
                           title (mapcar #'car daemons))))
           (matches (uiop:split-string result :separator '(#\Space)))
           (separator (position #\: result))
           (number (and separator (subseq result (1+ separator))))
           (evaluate (and separator (cdr (assoc (subseq result 0 separator) daemons :test #'string=)))))
      (cond ((zerop (length result)) (error "No isolated Bmacs frame titled ~S." title))
            ((cdr matches) (error "Multiple isolated Bmacs frames are titled ~S." title))
            ((not (and evaluate (plusp (length number)) (every #'digit-char-p number)))
             (error "Invalid macOS window match: ~S" result)))
      (funcall evaluate "(progn (redraw-display) (redisplay t) t)")
      ;; Stage beside TARGET so an old screenshot cannot satisfy the wait.
      (uiop:with-temporary-file (:pathname screenshot :prefix "bmacs-capture-"
                                :directory (uiop:pathname-directory-pathname target)
                                :type (pathname-type target))
        (checked-command (list "/usr/sbin/screencapture" "-x" "-o" "-l" number
                               (uiop:native-namestring screenshot)))
        (loop with deadline = (+ (get-internal-real-time) (* 5 internal-time-units-per-second))
              until (with-open-file (stream screenshot :element-type '(unsigned-byte 8)
                                                        :if-does-not-exist nil)
                      (and stream (plusp (file-length stream))))
              do (when (>= (get-internal-real-time) deadline)
                   (error "Screenshot for frame ~S at ~A is still missing or empty after 5 seconds."
                          title (uiop:native-namestring target)))
                 (sleep 0.05))
        (uiop:rename-file-overwriting-target screenshot target))
      target)))
