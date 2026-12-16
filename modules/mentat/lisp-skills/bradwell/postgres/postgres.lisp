;;;; postgres.lisp --- Bounded read-only Bradwell PostgreSQL queries

(defpackage #:postgres
  (:use #:cl)
  (:import-from #:mentat-kernel #:run-command #:auth-secret #:secret-value #:pmap)
  (:import-from #:mentat-http #:obj #:parse-json)
  (:export #:select #:select-to-file #:execute-approved #:with-tunnel #:clear-cache
           #:*repository*)
  (:documentation
   "Run bounded read-only queries against Bradwell's dev or prod PostgreSQL.

  (postgres:select \"dev\" \"SELECT id, status FROM jobs ORDER BY id DESC\")
  (postgres:select \"prod\" sql :max-rows 20 :statement-timeout-ms 10000)
  (postgres:select \"dev\" sql :explain t)     JSON plan, nothing executed
  (postgres:select \"dev\" sql :as :alist)    rows as alists in column order
  (postgres:with-tunnel (\"prod\")             several queries, one tunnel
    (list (postgres:select \"prod\" sql1) (postgres:select \"prod\" sql2)))
  (postgres:select-to-file \"prod\" sql \"/private/dir/result.json\" :max-rows 500)
  (postgres:execute-approved \"prod\" '(\"UPDATE ...\" \"DELETE ...\") :expect-rows '(3 1))

Use SELECT only for one bounded SELECT or WITH expression in the environment
Bob chose.  Read only the rows needed and avoid sensitive columns.  Ask Bob
before querying sensitive production data his request does not already
identify.  Never write to the database except through EXECUTE-APPROVED.

EXECUTE-APPROVED runs DML only after Bob has approved the exact SQL and
the environment it runs in.  Show him both and wait for his approval;
changing either needs a new approval.  It runs the statements in one
transaction, with the same timeouts and credential as SELECT, and
commits only if each statement changes exactly the number of rows its
entry in :EXPECT-ROWS gives.  It refuses to run without one expected
count per statement.  Otherwise it rolls back and signals an error
listing each statement's changed and expected counts.  Each statement
must start with INSERT, UPDATE, DELETE, MERGE or WITH and follows SELECT's
rules on semicolons, comments and backslashes.  Its output, including
RETURNING rows, is discarded.  On success it returns committed, the
expected and changed counts per statement, and timings.

SQL must start with SELECT or WITH and contain no semicolon, --, /*, */ or
backslash anywhere, including string literals.  Write a regex escape as a
bracket class instead, such as '[.]' for a literal dot.  The query runs in a
read-only transaction with statement and lock timeouts, connecting as the
environment's postgres credential, which must match Terraform's database
user.  It is not a dedicated read-only role.

To keep rows out of the conversation, use SELECT-TO-FILE.  For several
queries, wrap them in WITH-TUNNEL; each bare SELECT opens its own tunnel.
After an infrastructure change, run (postgres:clear-cache).  Failures name
the step and a safe category, never raw logs, SQL or rows, so a wrong table
or column name surfaces only as an unclassified query failure: take names
from the reference notes or the service's TypeORM entity (@Entity and
name: in @Column) before writing a query, not from guesses.  The skill needs
terraform, aws, session-manager-plugin and psql on PATH.

Before querying chat history, read references/chat-messages.md for how
sessions, messages, their parts and compaction checkpoints are stored.
To time a service query on prod data while returning only counts, follow
references/query-timing.md."))

(in-package #:postgres)

(defparameter *repository* (uiop:native-namestring "~/source/gist/bradwell-monorepo/")
  "Main Bradwell checkout, whose ignored .terraform state the queries need.")

(defparameter *bin* nil
  "Directory to take the programs from instead of PATH, for tests.")

(defparameter *password* nil
  "Database password to use instead of the authinfo credential, for tests.")

(defparameter *max-bytes* (* 8 1024 1024))

(defparameter *outputs* '("region" "aws_profile" "ec2_instance_id" "rds_endpoint"
                          "rds_database_name" "rds_port" "rds_master_username"))

(define-condition postgres-error (error)
  ((step :initarg :step :reader postgres-error-step)
   (reason :initarg :reason :reader postgres-error-reason))
  (:report (lambda (condition stream)
             (format stream "Bradwell PostgreSQL failed at ~A: ~A."
                     (postgres-error-step condition) (postgres-error-reason condition)))))

(defun fail (step reason) (error 'postgres-error :step step :reason reason))

(defparameter *diagnoses*
  '(("Backend initialization required|terraform init" "Terraform is not initialized in the main checkout (run terraform init)")
    ("InvalidGrantException|SSO token|Token has expired|UnauthorizedSSOToken|SSO session.*expired" "AWS SSO authentication needs renewal")
    ("AccessDenied|not authorized|UnauthorizedOperation" "AWS permission denied")
    ("TargetNotConnected" "SSM target is not connected")
    ("SessionManagerPlugin is not found|session-manager-plugin.*not found" "SSM plugin is unavailable")
    ("password authentication failed" "database authentication failed")
    ("statement timeout" "query exceeded statement timeout")
    ("read-only transaction" "database rejected a write in the read-only transaction")
    ("Connection refused|could not connect|timeout expired|timed out" "connection refused or timed out")))

(defun diagnose (log)
  "Return a safe failure category for LOG, withholding its text."
  (or (loop for (pattern reason) in *diagnoses*
            when (cl-ppcre:scan (cl-ppcre:create-scanner pattern :case-insensitive-mode t) log)
              return reason)
      "unclassified failure (raw diagnostic log withheld)"))

;;; Input

(defun validate-sql (sql)
  (unless (and (stringp sql) (str:non-blank-string-p sql) (<= (length sql) 200000))
    (error "SQL must be a nonempty string of at most 200000 characters."))
  (when (some (lambda (token) (search token sql)) '(";" "--" "/*" "*/" "\\"))
    (error "SQL must be one expression with no semicolons, comments or backslashes."))
  (unless (cl-ppcre:scan "(?i)^\\s*(select|with)\\b" sql)
    (error "SQL must start with SELECT or WITH.")))

(defun check-number (value maximum name)
  (unless (and (integerp value) (< 0 value) (<= value maximum))
    (error "~A must be a positive integer no greater than ~D, not ~S." name maximum value)))

(defun validate-dml (statements expect-rows)
  "Signal an error unless STATEMENTS are DML statements, each paired with an
expected row count in EXPECT-ROWS."
  (unless (and (consp statements) (<= (length statements) 50))
    (error "SQL must be a statement or a list of 1 to 50 statements."))
  (unless (and (listp expect-rows) (= (length expect-rows) (length statements))
               (every (lambda (count) (and (integerp count) (<= 0 count))) expect-rows))
    (error "EXPECT-ROWS must list one non-negative integer per statement, not ~S." expect-rows))
  (dolist (sql statements)
    (unless (and (stringp sql) (str:non-blank-string-p sql) (<= (length sql) 200000))
      (error "Each statement must be a nonempty string of at most 200000 characters."))
    (when (some (lambda (token) (search token sql)) '(";" "--" "/*" "*/" "\\"))
      (error "Each statement must be one statement with no semicolons, comments or backslashes."))
    (unless (cl-ppcre:scan "(?i)^\\s*(insert|update|delete|merge|with)\\b" sql)
      (error "Each statement must start with INSERT, UPDATE, DELETE, MERGE or WITH."))))

(defun script (sql max-rows timeout explain &optional alist)
  "Return the psql script that runs SQL read-only and prints one JSON value.
With ALIST, each row is an array of [column, value] pairs in column order."
  (format nil "BEGIN TRANSACTION READ ONLY;
SET LOCAL statement_timeout = ~D;
SET LOCAL lock_timeout = ~D;
~A
COMMIT;
"
          timeout (min timeout 5000)
          (if explain
              (format nil "EXPLAIN (FORMAT JSON)~%~A~%;" sql)
              (format nil "WITH limited AS (SELECT * FROM (
~A
) AS result_row LIMIT ~D)
SELECT json_build_object(
  'rows', COALESCE((SELECT json_agg(~A)
                    FROM (SELECT * FROM limited LIMIT ~D) AS returned_row), '[]'::json),
  'truncated', (SELECT count(*) > ~D FROM limited));"
                      sql (1+ max-rows)
                      (if alist
                          "COALESCE((SELECT json_agg(json_build_array(key, value))
                                       FROM json_each(to_json(returned_row))), '[]'::json)"
                          "to_jsonb(returned_row)")
                      max-rows max-rows))))

(defun dml-script (statements expect-rows timeout)
  "Return the psql script that runs STATEMENTS in one transaction, commits only
when each changed its EXPECT-ROWS count, and prints the counts as JSON."
  (let ((count-names (loop for i from 1 to (length statements) collect (format nil "changed_~D" i))))
    (format nil "BEGIN;
SET LOCAL statement_timeout = ~D;
SET LOCAL lock_timeout = ~D;
\\o /dev/null
~{~A~%;~%\\set ~A :ROW_COUNT~%~}\\o
SELECT ~{:~A = ~D~^ AND ~} AS approved \\gset
\\if :approved
COMMIT;
\\else
ROLLBACK;
\\endif
SELECT json_build_object('committed', :'approved'::boolean,
                         'changed', json_build_array(~{:~A~^, ~}));
"
            timeout (min timeout 5000)
            (mapcan #'list statements count-names)
            (mapcan #'list count-names expect-rows)
            count-names)))

;;; Processes

(defun program (name)
  (if *bin* (uiop:native-namestring (merge-pathnames name *bin*)) name))

(defun environment (aws-profile)
  "Child environment: AWS_PROFILE set and any inherited PGPASSWORD removed."
  (list (cons "AWS_PROFILE" aws-profile) (cons "PGPASSWORD" nil)))

(defvar *timings* nil
  "Seconds per step of the current query, most recent first.")

(defmacro timed (step &body body)
  "Run BODY, recording its elapsed seconds as STEP in *TIMINGS*."
  (let ((start (gensym)))
    `(let ((,start (get-internal-real-time)))
       (unwind-protect (progn ,@body)
         (push (cons ,step (/ (round (- (get-internal-real-time) ,start)
                                     (/ internal-time-units-per-second 1000))
                              1000.0))
               *timings*)))))

(defun terraform-outputs (directory profile)
  "Read *OUTPUTS* from the Terraform state in DIRECTORY, in parallel."
  (let* ((terraform (program "terraform")) ; specials do not reach PMAP's threads
         (values
          (pmap (lambda (name)
                  (multiple-value-bind (output errors status)
                      (run-command (list terraform (format nil "-chdir=~A" directory)
                                         "output" "-raw" name)
                                   :environment (environment profile))
                    (if (eql status 0) output (list :failed name errors))))
                *outputs*)))
    (let ((failure (find-if #'consp values)))
      (when failure
        (fail (format nil "terraform-~A" (second failure)) (diagnose (third failure)))))
    (loop for name in *outputs* for value in values
          collect (cons name value))))

(defun free-port ()
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (unwind-protect
         (progn (sb-bsd-sockets:socket-bind socket #(127 0 0 1) 0)
                (nth-value 1 (sb-bsd-sockets:socket-name socket)))
      (sb-bsd-sockets:socket-close socket))))

(defun port-open-p (port)
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (unwind-protect
         (handler-case (progn (sb-bsd-sockets:socket-connect socket #(127 0 0 1) port) t)
           (error () nil))
      (sb-bsd-sockets:socket-close socket))))

(defun process-tree (pid)
  "Return PID and its descendants, children first."
  (let ((children (mapcar #'parse-integer
                          (str:lines (ignore-errors (run-command (list "pgrep" "-P" (princ-to-string pid))))))))
    (append (mapcan #'process-tree children) (list pid))))

(defun alive-p (pid)
  "True when PID is running; a zombie awaiting its parent counts as stopped."
  (let ((state (str:trim (ignore-errors (run-command (list "ps" "-o" "stat=" "-p" (princ-to-string pid)))))))
    (and (plusp (length state)) (char/= #\Z (char state 0)))))

(defun stop-tree (process)
  "Stop PROCESS and its descendants: TERM, then KILL after a second."
  (let ((pids (process-tree (uiop:process-info-pid process))))
    (flet ((signal-all (signal)
             (dolist (pid pids) (ignore-errors (sb-posix:kill pid signal)))))
      (signal-all sb-posix:sigterm)
      (loop repeat 10 while (some #'alive-p pids) do (sleep 0.1))
      (when (some #'alive-p pids) (signal-all sb-posix:sigkill))
      (ignore-errors (uiop:wait-process process))
      (uiop:close-streams process))))

(defun call-with-tunnel (outputs function)
  "Open an SSM tunnel to the database in OUTPUTS and call FUNCTION with its
local port, stopping the tunnel afterwards."
  (flet ((output (name) (cdr (assoc name outputs :test #'string=))))
    (let* ((port (free-port))
           (log (uiop:tmpize-pathname (uiop:subpathname (uiop:temporary-directory) "bradwell-postgres-tunnel.log")))
           (process nil))
      (unwind-protect
           (progn
             (setf process
                   (uiop:launch-program
                    (list (program "aws") "--no-cli-pager" "ssm" "start-session"
                          "--target" (output "ec2_instance_id")
                          "--document-name" "AWS-StartPortForwardingSessionToRemoteHost"
                          "--parameters" (mentat-http:to-json
                                          (obj "host" (vector (output "rds_endpoint"))
                                               "portNumber" (vector (output "rds_port"))
                                               "localPortNumber" (vector (princ-to-string port))))
                          "--region" (output "region") "--profile" (output "aws_profile"))
                    :input nil :output log :if-output-exists :supersede :error-output :output
                    :environment (mentat-kernel:child-environment (environment (output "aws_profile")))))
             (timed "tunnel"
              (loop repeat 60
                   until (port-open-p port)
                   unless (uiop:process-alive-p process)
                     do (fail "tunnel" (diagnose (uiop:read-file-string log)))
                   do (sleep 0.2)
                   finally (unless (port-open-p port)
                             (fail "tunnel" "SSM tunnel did not become ready after 60 connection checks"))))
             (funcall function port))
        (when process (stop-tree process))
        (ignore-errors (delete-file log))))))

(defun run-psql (outputs port password script)
  (flet ((output (name) (cdr (assoc name outputs :test #'string=))))
    (multiple-value-bind (stdout errors status)
        (run-command (list (program "psql") "-X" "-q" "-A" "-t" "-v" "ON_ERROR_STOP=1"
                           "-h" "127.0.0.1" "-p" (princ-to-string port)
                           "-U" (output "rds_master_username") "-d" (output "rds_database_name") "-f" "-")
                     :input script
                     :environment (append (list (cons "PGPASSWORD" password) (cons "PGCONNECT_TIMEOUT" "10"))
                                          (list (cons "AWS_PROFILE" nil))))
      (unless (eql status 0) (fail "query" (diagnose errors)))
      (when (> (length stdout) *max-bytes*) (fail "query" "query output exceeded the byte limit"))
      (handler-case (parse-json (string-trim '(#\Space #\Newline) stdout))
        (error () (fail "query" "psql returned invalid JSON"))))))

;;; Terraform output cache

(defvar *cache* (make-hash-table :test 'equal)
  "Validated Terraform outputs by environment, checkout and program directory.")

(defvar *cache-lock* (sb-thread:make-mutex :name "postgres outputs"))

(defun clear-cache ()
  "Forget all cached Terraform outputs, as after an infrastructure change.
The next query in each environment reads them again."
  (sb-thread:with-mutex (*cache-lock*) (clrhash *cache*))
  t)

(defun read-outputs (directory profile)
  "Read and validate the Terraform outputs for PROFILE's environment."
  (let ((outputs (terraform-outputs directory profile)))
    (unless (equal profile (cdr (assoc "aws_profile" outputs :test #'string=)))
      (fail "terraform" "Terraform AWS profile does not match the selected environment"))
    (unless (equal "postgres" (cdr (assoc "rds_master_username" outputs :test #'string=)))
      (fail "terraform" "database username does not match the credential"))
    outputs))

(defun cached-outputs (key directory profile)
  "Return KEY's cached outputs, reading and caching them when absent."
  (or (sb-thread:with-mutex (*cache-lock*) (gethash key *cache*))
      (let ((outputs (timed "terraform" (read-outputs directory profile))))
        (sb-thread:with-mutex (*cache-lock*) (setf (gethash key *cache*) outputs)))))

(defun stale-location-p (condition)
  "True when CONDITION suggests the cached database location is wrong."
  (or (equal "tunnel" (postgres-error-step condition))
      (equal "connection refused or timed out" (postgres-error-reason condition))))

;;; Connections

(defstruct (connection (:constructor make-connection (environment key outputs password)))
  environment key outputs password port)

(defvar *connections* '()
  "Open WITH-TUNNEL connections in this thread, innermost first.")

(defun connect (environment)
  "Check ENVIRONMENT and the tools, then return its unopened connection."
  (unless (member environment '("dev" "prod") :test #'equal)
    (error "Environment must be \"dev\" or \"prod\", not ~S." environment))
  (unless *bin*
    (let ((missing (remove-if (lambda (tool)
                                (eql 0 (nth-value 2 (run-command (list "sh" "-c" (format nil "command -v ~A" tool))))))
                              '("terraform" "aws" "session-manager-plugin" "psql" "pgrep"))))
      (when missing (error "Bradwell PostgreSQL needs ~{~A~^, ~} on PATH." missing))))
  (let ((directory (format nil "~Ainfrastructure/environments/~A" *repository* environment))
        (profile (format nil "bradwell-~A" environment))
        (key (list environment *repository* (and *bin* (uiop:native-namestring *bin*)))))
    (unless (uiop:directory-exists-p directory)
      (error "Bradwell infrastructure directory is unavailable: ~A" directory))
    (make-connection environment key (cached-outputs key directory profile)
                     (or *password* (secret-value (auth-secret :host profile :user "postgres"))))))

(defun call-with-connection (connection function)
  "Open CONNECTION's tunnel, call FUNCTION with it and close the tunnel.
A failure suggesting a stale database location drops the cached outputs."
  (handler-bind ((postgres-error
                   (lambda (condition)
                     (when (stale-location-p condition)
                       (sb-thread:with-mutex (*cache-lock*)
                         (remhash (connection-key connection) *cache*))))))
    (call-with-tunnel (connection-outputs connection)
                      (lambda (port)
                        (setf (connection-port connection) port)
                        (funcall function connection)))))

(defun call-with-database-tunnel (environment function)
  (let ((*timings* '()))
    (call-with-connection (connect environment)
                          (lambda (connection)
                            (let ((*connections* (cons connection *connections*)))
                              (funcall function))))))

(defmacro with-tunnel ((environment) &body body)
  "Run BODY with one tunnel to ENVIRONMENT's database, closing it afterwards.
SELECT and EXECUTE-APPROVED calls for ENVIRONMENT in BODY's thread reuse
the tunnel; calls in other threads open their own.  Without it, each call
opens an SSM tunnel, runs psql and closes the tunnel, also when cancelled,
which takes about 3 seconds."
  `(call-with-database-tunnel ,environment (lambda () ,@body)))

;;; Entry point

(defun timings-object ()
  (apply #'obj (loop for (step . seconds) in (reverse *timings*)
                     append (list step seconds))))

(defun call-in-environment (environment function)
  "Call FUNCTION with a connection to ENVIRONMENT, reusing an enclosing
WITH-TUNNEL's or opening a tunnel for the call."
  (let ((active (find environment *connections* :key #'connection-environment :test #'equal)))
    (if active
        (funcall function active)
        (call-with-connection (connect environment) function))))

(defun select (environment sql &key (max-rows 100) (statement-timeout-ms 30000) explain
                                (as :hash-table))
  "Run one bounded read-only SELECT or WITH expression in ENVIRONMENT, \"dev\"
or \"prod\", and return an object with rows, truncated and timings.

Rows holds at most MAX-ROWS, up to 500; truncated is true when more matched.
Rows is a vector of EQUAL hash tables keyed by column name.  With AS :ALIST,
rows is instead a list of alists, each ((\"column\" . value) ...) in SQL
column order, keeping duplicate column names; no rows gives NIL.  JSON null
is the symbol NULL either way.  Timings gives seconds per step; it has
terraform only when the outputs were read.  With EXPLAIN, return
PostgreSQL's JSON plan in plan instead, without executing SQL; ANALYZE is
never used.  Output above 8 MB is refused.

The database location comes from Terraform outputs in the main checkout,
read on first use per environment and cached in the kernel.  A tunnel or
connection failure drops that environment's cached outputs, so the next
call reads them again.  Inside WITH-TUNNEL for ENVIRONMENT, reuse its
tunnel."
  (validate-sql sql)
  (check-number max-rows 500 "MAX-ROWS")
  (check-number statement-timeout-ms 120000 "STATEMENT-TIMEOUT-MS")
  (unless (member as '(:hash-table :alist))
    (error "AS must be :HASH-TABLE or :ALIST, not ~S." as))
  (let* ((*timings* '())
         (alist (eq as :alist))
         (script (script sql max-rows statement-timeout-ms explain alist))
         (value (call-in-environment
                 environment
                 (lambda (connection)
                   (timed "query" (run-psql (connection-outputs connection) (connection-port connection)
                                            (connection-password connection) script)))))
         (times (timings-object)))
    (cond (explain (obj "plan" value "timings" times))
          (t (when alist
               (setf (gethash "rows" value)
                     (map 'list (lambda (row)
                                  (map 'list (lambda (pair) (cons (aref pair 0) (aref pair 1))) row))
                          (gethash "rows" value))))
             (setf (gethash "timings" value) times)
             value))))

(defun execute-approved (environment sql &key (expect-rows nil expect-rows-p)
                                             (statement-timeout-ms 30000))
  "Run SQL, Bob-approved DML, in ENVIRONMENT, \"dev\" or \"prod\", in one
transaction.  SQL is one statement or a list of them; EXPECT-ROWS is a list
with the exact number of rows each statement must change.  Commit only when
every count matches and return committed, statements (expected and changed
per statement) and timings.  Otherwise roll back and signal POSTGRES-ERROR
listing each statement's changed and expected counts.  A failing statement
or commit rolls back and signals POSTGRES-ERROR with a safe category.
Inside WITH-TUNNEL for ENVIRONMENT, reuse its tunnel."
  (let ((statements (if (stringp sql) (list sql) sql)))
    (unless expect-rows-p
      (error "EXECUTE-APPROVED needs :EXPECT-ROWS, one expected row count per statement."))
    (validate-dml statements expect-rows)
    (check-number statement-timeout-ms 120000 "STATEMENT-TIMEOUT-MS")
    (let* ((*timings* '())
           (script (dml-script statements expect-rows statement-timeout-ms))
           (value (call-in-environment
                   environment
                   (lambda (connection)
                     (timed "query" (run-psql (connection-outputs connection) (connection-port connection)
                                              (connection-password connection) script)))))
           (changed (coerce (gethash "changed" value) 'list))
           (report (loop for expected in expect-rows for count in changed
                         collect (obj "expected" expected "changed" count))))
      (unless (= (length changed) (length statements))
        (fail "verify" "psql did not report a row count for every statement"))
      (unless (gethash "committed" value)
        (fail "verify" (format nil "rolled back; changed ~{~A~^, ~} rows where ~{~A~^, ~} were expected"
                               changed expect-rows)))
      (obj "committed" t "statements" (coerce report 'vector) "timings" (timings-object)))))

;;; Saving results privately

(defun git-checkout-p (directory)
  "True when DIRECTORY or one of its parents holds a .git entry."
  (loop for dir = (pathname-directory directory) then (butlast dir)
        while dir
        thereis (probe-file (make-pathname :directory (append dir '(".git"))
                                           :name nil :type nil :defaults directory))
        thereis (probe-file (make-pathname :directory dir :name ".git" :type nil
                                           :defaults directory))))

(defun user-symlink-p (path)
  "True when a component of the absolute PATH is a symlink not owned by root.
Root-owned system links such as macOS's /var are not attacker-controlled."
  (loop for end = (position #\/ path :start 1) then (position #\/ path :start (1+ end))
        for prefix = (subseq path 0 (or end (length path)))
        for stat = (sb-posix:lstat prefix)
        thereis (and (= sb-posix:s-iflnk (logand sb-posix:s-ifmt (sb-posix:stat-mode stat)))
                     (/= 0 (sb-posix:stat-uid stat)))
        while end))

(defun check-destination (destination)
  "Return DESTINATION's native path after refusing unsafe locations."
  (let* ((path (uiop:native-namestring destination))
         (pathname (uiop:parse-native-namestring path))
         (directory (uiop:pathname-directory-pathname pathname))
         (native (string-right-trim "/" (uiop:native-namestring directory))))
    (flet ((refuse (why) (fail "destination" why)))
      (unless (and (uiop:absolute-pathname-p pathname) (pathname-name pathname))
        (refuse "use an absolute file path"))
      (unless (uiop:directory-exists-p directory) (refuse "the directory does not exist"))
      (when (user-symlink-p native) (refuse "the directory is reached through a symlink"))
      (unless (zerop (logand #o077 (sb-posix:stat-mode (sb-posix:stat native))))
        (refuse "the directory is not owner-only"))
      (when (git-checkout-p directory) (refuse "the directory is inside a Git checkout"))
      (when (or (probe-file pathname) (ignore-errors (sb-posix:lstat path)))
        (refuse "the file already exists"))
      path)))

(defun select-to-file (environment sql destination &key (max-rows 100) (statement-timeout-ms 30000))
  "Run SELECT and write its JSON result to the new file DESTINATION, owner-only
(0600), to keep rows out of the conversation.  Return only the path, row
count and truncated, never rows.  DESTINATION's directory must be
owner-only, reached through no symlinks except root's, and outside any Git
checkout."
  (let* ((path (check-destination destination))
         (result (select environment sql :max-rows max-rows
                                         :statement-timeout-ms statement-timeout-ms))
         (json (mentat-http:to-json result))
         (fd (handler-case
                 (sb-posix:open path (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-excl
                                             sb-posix:o-nofollow)
                                #o600)
               (sb-posix:syscall-error () (fail "destination" "the file could not be created")))))
    (with-open-stream (stream (sb-sys:make-fd-stream fd :output t :external-format :utf-8
                                                        :auto-close t))
      (write-string json stream))
    (obj "saved" path
         "rows" (length (gethash "rows" result))
         "truncated" (gethash "truncated" result)
         "timings" (gethash "timings" result))))
