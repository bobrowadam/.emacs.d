(in-package #:pi-update)

(defparameter *harness* (asdf:system-relative-pathname "pi-update" "harness/"))

(defvar *root*)
(defvar *environment*)

(defun harness (name)
  (namestring (merge-pathnames name *harness*)))

(defun root-path (name)
  (namestring (merge-pathnames name *root*)))

(defun last-json (text)
  "Parse the last nonblank line of TEXT as JSON, or return NIL."
  (let ((line (find-if (lambda (line) (plusp (length (string-trim " " line))))
                       (reverse (uiop:split-string text :separator '(#\Newline))))))
    (and line (ignore-errors (parse-json line)))))

(defun tail (text &optional (count 600))
  (subseq text (max 0 (- (length text) count))))

(defun rpc (cwd args &key prompt)
  "Run harness/rpc.mjs in CWD with Pi ARGS and return its parsed summary."
  (ensure-directories-exist (uiop:ensure-directory-pathname cwd))
  (multiple-value-bind (output errors status)
      (run-command (list* "node" (harness "rpc.mjs") cwd "--" args)
                   :directory *root*
                   :environment (acons "PROMPT" prompt *environment*))
    (or (last-json output)
        (obj "error" (format nil "exit ~a: ~a" status (tail errors))))))

(defun has-event (summary predicate)
  (some predicate (coerce (or (jget summary "events") #()) 'list)))

(defun event-type-p (type)
  (lambda (event) (equal (jget event "type") type)))

(defun used-percent-p (percent)
  (let ((needle (format nil "\"usedPercent\":~d" percent)))
    (lambda (event) (search needle (or (jget event "text") "")))))

(defun message-count (summary)
  (length (or (jget summary "messages") #())))

(defun probe-statuses ()
  (let ((file (root-path "probe.log")))
    (when (probe-file file)
      (mapcar (lambda (line) (jget (parse-json line) "status"))
              (remove "" (uiop:read-file-lines file) :test #'string=)))))

(defun stored-sessions ()
  (length (directory (merge-pathnames "agent/sessions/**/*.jsonl" *root*))))

(defun check (name ok summary)
  (format t "~&~:[FAIL~;ok  ~] ~(~a~)~%" ok name)
  (list :check name :ok (and ok t)
        :detail (if ok
                    (jget summary "sessionFile")
                    (or (jget summary "error") (to-json summary)))))

(defun start-mock ()
  "Start the mock Anthropic server on a free port. Return the process and port."
  (let* ((process (uiop:launch-program
                   (list "env" "MOCK_FAIL_FIRST=1" "node" (harness "mock-anthropic.mjs") "0")
                   :output :stream :error-output nil))
         (line (read-line (uiop:process-info-output process) nil)))
    (unless (and line (search "listening " line))
      (uiop:terminate-process process)
      (error "Mock Anthropic server did not start: ~s" line))
    (values process (parse-integer line :start (length "listening ")))))

(defun install-pi (version)
  "Install Pi VERSION under *ROOT*prefix/ and return its CLI script path."
  (let ((prefix (root-path "prefix/")))
    (ensure-directories-exist prefix)
    (format t "~&Installing @earendil-works/pi-coding-agent@~a in ~a~%" version prefix)
    (multiple-value-bind (output errors status)
        (run-command (list "npm" "install" "--no-audit" "--no-fund" "--prefix" prefix
                           (format nil "@earendil-works/pi-coding-agent@~a" version))
                     :directory *root*)
      (declare (ignore output))
      (unless (zerop status)
        (error "npm install failed (~a): ~a" status (tail errors))))
    (let* ((package (merge-pathnames "node_modules/@earendil-works/pi-coding-agent/" prefix))
           (json (parse-json (uiop:read-file-string (merge-pathnames "package.json" package))))
           (installed (jget json "version")))
      (unless (equal installed version)
        (error "Installed Pi ~a, expected ~a" installed version))
      (namestring (merge-pathnames (jget json "bin" "pi") package)))))

(defun extension-pi-version (extensions)
  (let ((file (merge-pathnames "node_modules/@earendil-works/pi-coding-agent/package.json"
                               extensions)))
    (and (probe-file file) (jget (parse-json (uiop:read-file-string file)) "version"))))

(defun side-session (extensions cli file id cwd model base-args)
  "Run Mentat's real SideSession against the isolated Pi through jiti."
  (let ((jiti (first (directory (merge-pathnames
                                 ".pnpm/jiti@*/node_modules/jiti/lib/jiti-register.mjs"
                                 (merge-pathnames "node_modules/" extensions))))))
    (unless jiti
      (return-from side-session (obj "error" "jiti is not installed in the checkout")))
    (multiple-value-bind (output errors status)
        (run-command (list* "node" "--import" (namestring jiti) (harness "side.ts")
                            (string-right-trim "/" (namestring extensions)) cli file id cwd model
                            "--" (append base-args (list "--session" file)))
                     :directory *root* :environment *environment*)
      (or (last-json output)
          (obj "error" (format nil "exit ~a: ~a" status (tail errors)))))))

(defun remove-side-file (summary)
  (let* ((file (jget summary "file"))
         (directory (and (stringp file) (uiop:pathname-directory-pathname file))))
    (when (and directory (search "mentat-side-" (namestring directory)))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defun smoke (version &key (checkout (session-directory))
                           (model "anthropic/claude-haiku-5-5") keep)
  "Install Pi VERSION in a fresh /tmp root and smoke-test it with Mentat's extensions.

The isolated Pi gets its own PI_CODING_AGENT_DIR, which routes the anthropic
provider to a local mock server; it never touches live profiles, sessions or
credentials and makes no real provider calls. CHECKOUT is the Mentat checkout
whose pi-extensions are loaded; run pnpm install there first so its Pi
dependencies match VERSION. MODEL must be an Anthropic model in VERSION's
catalog.

Checks, in order: a new session whose first request gets 429 (Pi retries,
subscription usage records the 429 and 200 headers), resume with --session,
directory move with --fork and --session-id, a side fork with --session-dir
and --mentat-kernel-guest, and Mentat's real SideSession. A failed new
session skips the rest.

Return (:ok BOOL :version V :extension-pi V :root DIR :checks LIST). Delete
the root when every check passes unless KEEP is true; otherwise report it.
Signal an error when npm install or the mock server fails."
  (let* ((extensions (merge-pathnames "pi-extensions/" (uiop:ensure-directory-pathname checkout)))
         (*root* (uiop:ensure-directory-pathname
                  (format nil "/tmp/pi-smoke-~a-~d/" version (get-universal-time))))
         (extension-pi (extension-pi-version extensions))
         (checks '())
         mock)
    (unless (probe-file (merge-pathnames "node_modules/" extensions))
      (error "~a has no node_modules; run pnpm install first" extensions))
    (when (probe-file *root*)
      (error "~a already exists" *root*))
    (unless (equal extension-pi version)
      (format t "~&Warning: ~a has Pi ~a installed, not ~a~%" extensions extension-pi version))
    (unwind-protect
         (let ((cli (install-pi version)))
           (multiple-value-bind (process port) (start-mock)
             (setf mock process)
             (ensure-directories-exist (root-path "agent/"))
             (with-open-file (out (root-path "agent/models.json") :direction :output)
               (format out "{ \"providers\": { \"anthropic\": { \"baseUrl\": \"http://127.0.0.1:~d\" } } }~%" port))
             (with-open-file (out (root-path "agent/settings.json") :direction :output)
               (format out "{ \"retry\": { \"enabled\": true, \"maxRetries\": 2, \"baseDelayMs\": 100 } }~%")))
           (let* ((*environment*
                    `(("PI_BIN" . ,(root-path "prefix/node_modules/.bin/pi"))
                      ("PI_CODING_AGENT_DIR" . ,(root-path "agent"))
                      ("PI_CODING_AGENT_SESSION_DIR" . nil)
                      ("ANTHROPIC_API_KEY" . "mock-key")
                      ("PROBE_LOG" . ,(root-path "probe.log"))))
                  (project-a (root-path "projA"))
                  (base-args (list "--no-extensions"
                                   "-e" (namestring (merge-pathnames "src/subscription-usage/index.ts" extensions))
                                   "-e" (harness "probe.ts")
                                   "--model" model "--no-skills"))
                  (new (rpc project-a base-args :prompt "hello"))
                  (file (jget new "sessionFile"))
                  (id (jget new "sessionId")))
             (push (check :new-session-retry
                          (and file
                               (equal (jget new "model") model)
                               (= (message-count new) 3)
                               (has-event new (event-type-p "auto_retry_start"))
                               (has-event new (event-type-p "auto_retry_end"))
                               (has-event new (used-percent-p 97))
                               (has-event new (used-percent-p 42))
                               (equal (probe-statuses) '(429 200)))
                          new)
                   checks)
             (when file
               (let ((resume (rpc project-a (append base-args (list "--session" file)) :prompt "again")))
                 (push (check :resume (and (equal (jget resume "sessionFile") file)
                                           (= (message-count resume) 5))
                              resume)
                       checks))
               (let ((move (rpc (root-path "projB")
                                (append base-args (list "--fork" file "--session-id" id)))))
                 (push (check :directory-move
                              (and (equal (jget move "sessionId") id)
                                   (search "projB" (or (jget move "sessionFile") ""))
                                   (= (message-count move) 5))
                              move)
                       checks))
               (let ((side (rpc project-a
                                (append base-args (list "--fork" file "--session-id" id
                                                        "--session-dir" (root-path "side")
                                                        "--mentat-kernel-guest"))
                                :prompt "side q")))
                 (push (check :side-fork
                              (and (search (root-path "side/") (or (jget side "sessionFile") ""))
                                   (= (message-count side) 7))
                              side)
                       checks))
               (let* ((before (stored-sessions))
                      (side (side-session extensions cli file id project-a model base-args)))
                 (push (check :side-session
                              (and (equal (jget side "answer" "type") "answer")
                                   (stringp (jget side "file"))
                                   (probe-file (jget side "file"))
                                   (= (stored-sessions) before))
                              side)
                       checks)
                 (remove-side-file side)))))
      (when mock
        (uiop:terminate-process mock)
        (uiop:wait-process mock)))
    (let ((ok (and checks (every (lambda (check) (getf check :ok)) checks))))
      (unless (or keep (not ok))
        (uiop:delete-directory-tree *root* :validate (lambda (path) (search "/tmp/pi-smoke-" (namestring path)))))
      (list :ok ok :version version :extension-pi extension-pi
            :root (and (or keep (not ok)) (namestring *root*))
            :checks (reverse checks)))))
