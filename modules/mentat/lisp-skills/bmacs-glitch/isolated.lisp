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
Return the private socket directory as a third value. New frames default to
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
               (values #'evaluate #'stop directory))
          (unless ready (stop)))))))

(defun mentat-instance (worktree &key (title "Mentat graphical tests"))
  "Load Mentat from WORKTREE in isolated Bmacs and open a non-focusing NS frame.
Return EVAL and STOP as in ISOLATED-BMACS. EVAL also accepts :TIMEOUT in
seconds (default 30). A deadline kills the daemon and signals SB-EXT:TIMEOUT.
TITLE names the frame. Use a disposable session registry and disable Mentat
notification sounds. Requires the local Elpaca builds."
  (check-type title string)
  (let* ((root (uiop:ensure-directory-pathname
                (uiop:ensure-absolute-pathname worktree (mentat-kernel:session-directory))))
         (tests (merge-pathnames "test/" root))
         (builds (loop for name in '("vui" "consult" "cape" "compat" "modus-themes" "xterm-color")
                       collect (merge-pathnames
                                (format nil ".emacs.d/elpaca/builds/~A/" name)
                                (user-homedir-pathname))))
         (mentat (merge-pathnames "mentat.el" root)))
    (unless (and (probe-file mentat) (uiop:directory-exists-p tests))
      (error "Expected mentat.el and test/ in ~A." root))
    (dolist (path builds)
      (unless (uiop:directory-exists-p path)
        (error "Missing Elpaca build: ~A" path)))
    (multiple-value-bind (evaluate stop directory) (isolated-bmacs)
      (let ((registry (uiop:native-namestring (merge-pathnames "sessions.eld" directory)))
            ready)
        (flet ((evaluate-mentat (form &key (timeout 30))
                 (check-type timeout (real (0) *))
                 (handler-case (sb-ext:with-timeout timeout (funcall evaluate form))
                   (sb-ext:timeout (condition)
                     (funcall stop)
                     (error condition)))))
          (unwind-protect
               (progn
                 (unless (string= "t"
                                  (evaluate-mentat
                                   (format nil
                                           "(progn
  (defvar bmacs-glitch--worktree ~S)
  (setq load-path (append '(~{~S~^ ~}) load-path))
  (setq mentat-registry-file ~S)
  (require 'mentat ~S)
  (unless (equal mentat-registry-file ~S)
    (error ~S))
  (setq mentat-waiting-sound nil
        mentat-error-sound nil
        mentat-inbox-urgent-sound nil)
  (defvar bmacs-glitch--frame (make-frame '((window-system . ns) (name . ~S))))
  (display-graphic-p bmacs-glitch--frame))"
                                           (uiop:native-namestring root)
                                           (mapcar #'uiop:native-namestring (list* root tests builds))
                                           registry (uiop:native-namestring mentat) registry
                                           "Mentat did not keep the isolated registry path" title)))
                   (error "Expected a graphical Bmacs frame."))
                 (setf ready t)
                 (values #'evaluate-mentat stop))
            (unless ready (funcall stop))))))))

(defun capture-rpc-fixture (evaluate events directory &key (buffer-name "*Mentat RPC fixture*"))
  "Feed EVENTS through Mentat in the graphical instance owned by EVALUATE.
EVALUATE comes from MENTAT-INSTANCE. EVENTS is a nonempty list of trusted
Pi RPC event objects, one JSON string per line, in wire order (not RPC
responses or diagnostic records). No Pi process starts. Leave BUFFER-NAME
visible in the isolated frame; the name must not already be in use.
Return the absolute pathname of a new diagnostic JSONL file in DIRECTORY.
Relative replay uses the elapsed timings of this feed, not of its source.
The buffer enables mentat-gpu-cards-mode, as REPLAY-HISTORY does."
  (check-type buffer-name string)
  (unless (and (consp events)
               (every (lambda (event)
                        (and (stringp event) (plusp (length event))
                             (not (find #\Newline event)) (not (find #\Return event))))
                      events))
    (error "Expected a nonempty list of single-line Pi RPC event strings."))
  (let ((directory (uiop:ensure-directory-pathname
                    (uiop:ensure-absolute-pathname directory (mentat-kernel:session-directory)))))
    (uiop:with-temporary-file (:stream stream :pathname input :type "jsonl"
                              :external-format :utf-8)
      (dolist (event events) (write-line event stream))
      (finish-output stream)
      (let* ((result
               (funcall evaluate
                        (format nil
                                "(with-selected-frame bmacs-glitch--frame
  (when (get-buffer ~S) (error \"Fixture buffer already exists\"))
  (let* ((mentat-diagnostic-capture-directory ~S)
         (mentat--diagnostic-capture-requested t)
         (connection (mentat--rpc-make-connection))
         (recorder (mentat--diagnostic-install connection))
         (session (mentat--session-make :connection connection :ready t))
         (received (list 0))
         view buffer complete)
    (unwind-protect
        (progn
          (unless (mentat--diagnostic-recorder-persistent recorder)
            (error \"Cannot create diagnostic capture in %s\" mentat-diagnostic-capture-directory))
          (setq view (mentat--buffer-create ~S)
                buffer (mentat--buffer-buffer view))
          (set-window-buffer (selected-window) buffer)
          ;; Match replay-history: -Q does not enable card decorations.
          (with-current-buffer buffer (mentat-gpu-cards-mode 1))
          (setf (mentat--buffer-session view) session
                (mentat--rpc-connection-event-handler connection)
                (apply-partially
                 (lambda (session view received _connection raw)
                   (unless (stringp (alist-get 'type raw))
                     (error \"Missing RPC event type\"))
                   (mentat--session-handle-event
                    session raw
                    (lambda (_session event normalized)
                      (mentat--buffer-handle-event view event normalized)))
                   (cl-incf (car received)))
                 session view received))
          (with-temp-buffer
            (let ((coding-system-for-read 'utf-8-unix))
              (insert-file-contents ~S))
            (let ((line 0))
              (while (not (eobp))
                (cl-incf line)
                ;; Settling a run normally queries Pi for session totals.
                ;; There are no outbound RPC responses in a fixture.
                (cl-letf (((symbol-function 'mentat--session-get-stats) #'ignore))
                  (mentat--rpc-process-filter
                   connection (buffer-substring-no-properties
                               (point) (progn (forward-line 1) (point)))))
                (unless (= line (car received))
                  (error \"Pi RPC event on line %d did not dispatch\" line)))))
          (unless (mentat--diagnostic-recorder-persistent recorder)
            (error \"Diagnostic capture failed while feeding RPC events\"))
          (redisplay t)
          (setq complete t)
          (file-name-nondirectory (mentat--diagnostic-recorder-file recorder)))
      (when view (setf (mentat--buffer-session view) nil))
      (mentat--diagnostic-release connection)
      (when (and buffer (not complete)) (kill-buffer buffer)))))"
                                buffer-name (uiop:native-namestring directory) buffer-name
                                (uiop:native-namestring input))))
             (name (let ((*read-eval* nil)) (read-from-string result))))
        (check-type name string)
        (merge-pathnames name directory)))))

(defun replay-history (evaluate session-file &key (start 1) end (buffer-name "*Mentat history fixture*"))
  "Render saved Pi history through Mentat in the instance owned by EVALUATE.
EVALUATE comes from MENTAT-INSTANCE. SESSION-FILE is a Pi session JSONL file.
Lines START to END, numbered from 1 and inclusive, become the entries of a
get_entries response, rendered as when Mentat reopens a session. END defaults
to the last line. The session header line is skipped. The first entry
becomes the root, so a slice of a long session renders on its own, and the
last entry is the leaf. Leave BUFFER-NAME visible in the isolated frame; the
name must not already be in use. Return the number of entries rendered."
  (check-type buffer-name string)
  (check-type start (integer 1 *))
  (check-type end (or null (integer 1 *)))
  (let ((path (uiop:native-namestring
               (uiop:ensure-absolute-pathname session-file (mentat-kernel:session-directory)))))
    (unless (probe-file path) (error "No session file at ~A." path))
    (parse-integer
     (funcall evaluate
              (format nil "(with-selected-frame bmacs-glitch--frame
  (when (get-buffer ~S) (error \"History buffer already exists\"))
  (let (entries)
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8-unix))
        (insert-file-contents ~S))
      (goto-char (point-min))
      (forward-line ~D)
      (while (and (not (eobp)) ~:[t~;~:*(< (line-number-at-pos) ~D)~])
        (let ((entry (json-parse-string
                      (buffer-substring-no-properties (point) (line-end-position))
                      :object-type 'alist :null-object nil :false-object :false)))
          (unless (equal (alist-get 'type entry) \"session\") (push entry entries)))
        (forward-line 1)))
    (setq entries (nreverse entries))
    (unless entries (error \"No history entries in the selected lines\"))
    (setf (alist-get 'parentId (car entries)) nil)
    (let* ((vui-render-delay nil)
           (view (mentat--buffer-create ~S))
           (buffer (mentat--buffer-buffer view)))
      (set-window-buffer (selected-window) buffer)
      (with-current-buffer buffer
        (mentat-gpu-cards-mode 1)
        (mentat--buffer-handle-entries
         view `((type . \"response\") (command . \"get_entries\") (success . t)
                (data (entries . ,(vconcat entries))
                      (leafId . ,(alist-get 'id (car (last entries))))))))
      (redisplay t)
      (length entries))))"
                      buffer-name path (1- start) (and end (1+ end)) buffer-name)))))

(defun run-ert (evaluate test-files tests &key (timeout 15))
  "Run exact ERT test names in the graphical frame from MENTAT-INSTANCE.
TEST-FILES are paths relative to the Mentat worktree or absolute paths.
TESTS is a list of name strings. Return one plist per test run, in order,
with :TEST, :STATUS, and printed Emacs :RESULT (NIL on timeout).
TIMEOUT is a wall-clock limit in seconds for each test. A timeout stops the
Bmacs daemon and ends the run. Test files load before the per-test clock starts."
  (check-type timeout (real (0) *))
  (dolist (name tests) (check-type name string))
  (funcall evaluate
           (format nil "(with-selected-frame bmacs-glitch--frame
  (let ((default-directory bmacs-glitch--worktree))
    (require 'ert)
    (dolist (file '(~{~S~^ ~})) (load (expand-file-name file) nil t))))"
                   (mapcar #'namestring test-files)))
  (loop for name in tests
        for result = (handler-case
                         (funcall evaluate
                                  (format nil "(with-selected-frame bmacs-glitch--frame
  (let* ((default-directory bmacs-glitch--worktree)
         (result (ert-run-test (ert-get-test (intern ~S)))))
    (cond ((ert-test-passed-p result) '(passed))
          ((ert-test-skipped-p result) (list 'skipped (ert-test-skipped-condition result)))
          (t (list 'failed (and (ert-test-result-with-condition-p result)
                               (ert-test-result-with-condition-condition result)))))))" name)
                                  :timeout timeout)
                       (sb-ext:timeout () nil))
        collect (list :test name :status (cond ((null result) :timeout)
                                               ((string= result "(passed)") :passed)
                                               ((uiop:string-prefix-p "(skipped " result) :skipped)
                                               (t :failed))
                      :result result)
        until (null result)))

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
