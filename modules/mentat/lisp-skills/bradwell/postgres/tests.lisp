;;;; tests.lisp --- Offline tests for the postgres skill, using fake programs

(defpackage #:bradwell-postgres-tests
  (:use #:cl)
  (:import-from #:mentat-http #:jget)
  (:export #:run-tests))

(in-package #:bradwell-postgres-tests)

(defparameter *terraform* "#!/bin/sh
dir=$(dirname \"$0\")
echo x >> \"$dir/terraform-calls\"
test -e \"$dir/terraform-fails\" && { echo 'Error: Backend initialization required' >&2; exit 1; }
case \"$4\" in
  region) printf us-east-1 ;; aws_profile) printf \"$AWS_PROFILE\" ;;
  ec2_instance_id) printf i-123 ;; rds_endpoint) printf db.internal ;;
  rds_database_name) printf app ;; rds_port) printf 5432 ;; rds_master_username) printf postgres ;;
esac
")

;; The fake aws keeps a plugin-like child that listens on the local port.
(defparameter *aws* "#!/bin/sh
dir=$(dirname \"$0\")
test -e \"$dir/tunnel-fails\" && { echo 'An error occurred (TargetNotConnected)' >&2; exit 254; }
port=$(printf '%s' \"$9\" | sed 's/.*localPortNumber\":\\[\"\\([0-9]*\\)\".*/\\1/')
python3 -c '
import signal, socket, sys, time
if sys.argv[2] == \"stubborn\": signal.signal(signal.SIGTERM, signal.SIG_IGN)
s = socket.socket(); s.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
s.bind((\"127.0.0.1\", int(sys.argv[1]))); s.listen()
while True: time.sleep(1)
' \"$port\" \"$(test -e \"$dir/stubborn\" && echo stubborn || echo plain)\" &
echo $! > \"$dir/plugin.pid\"
wait
")

(defparameter *psql* "#!/bin/sh
dir=$(dirname \"$0\")
cat > \"$dir/script.sql\"
test \"$PGPASSWORD\" = secret-pw || { echo 'FATAL: password authentication failed' >&2; exit 2; }
test -n \"$AWS_PROFILE\" && { echo 'AWS_PROFILE leaked' >&2; exit 3; }
test -e \"$dir/psql-mode\" && case $(cat \"$dir/psql-mode\") in
  slow) exec sleep 31.5 ;;
  timeout) echo 'ERROR: canceling statement due to statement timeout' >&2; exit 3 ;;
  secret) echo 'ERROR: relation users_secret_9f does not exist' >&2; exit 3 ;;
esac
test -e \"$dir/psql-output\" && exec cat \"$dir/psql-output\"
if grep -q EXPLAIN \"$dir/script.sql\"; then echo '[{\"Plan\":{\"Node Type\":\"Seq Scan\"}}]'
else echo '{\"rows\":[{\"id\":1}],\"truncated\":false}'; fi
")

(defun expect-error (message thunk)
  (let ((condition (handler-case (progn (funcall thunk) nil) (error (condition) condition))))
    (assert (and condition (search message (princ-to-string condition)))
            (condition) "Expected an error containing ~S, got ~S." message condition)
    condition))

(defun write-program (directory name text)
  (let ((path (merge-pathnames name directory)))
    (with-open-file (out path :direction :output :if-exists :supersede) (write-string text out))
    (sb-posix:chmod (uiop:native-namestring path) #o755)))

(defun flag (directory name &optional (contents ""))
  (with-open-file (out (merge-pathnames name directory) :direction :output :if-exists :supersede)
    (write-string contents out)))

(defun unflag (directory name) (uiop:delete-file-if-exists (merge-pathnames name directory)))

(defun plugin-pid (directory)
  (parse-integer (uiop:read-file-string (merge-pathnames "plugin.pid" directory)) :junk-allowed t))

(defun assert-stopped (directory)
  (let ((pid (plugin-pid directory)))
    (assert (not (postgres::alive-p pid)) () "Tunnel plugin ~D is still running." pid)))

(defun terraform-calls (directory)
  (let ((file (merge-pathnames "terraform-calls" directory)))
    (if (probe-file file) (length (str:lines (uiop:read-file-string file))) 0)))

(defun run-tests ()
  ;; Validation fails before any program runs.
  (dolist (sql '("" "DELETE FROM jobs" "SELECT 1; SELECT 2" "SELECT 1 -- x" "SELECT '\\\\'" "SELECT /* x */ 1"))
    (expect-error "SQL" (lambda () (postgres:select "dev" sql))))
  (expect-error "Environment" (lambda () (postgres:select "staging" "SELECT 1")))
  (expect-error "MAX-ROWS" (lambda () (postgres:select "dev" "SELECT 1" :max-rows 501)))
  (assert (search "LIMIT 6)" (postgres::script "SELECT 1" 5 1000 nil)))
  (assert (search "lock_timeout = 1000" (postgres::script "SELECT 1" 5 1000 nil)))
  (assert (not (search "ANALYZE" (postgres::script "SELECT 1" 5 1000 t))))
  (assert (search "to_jsonb(returned_row)" (postgres::script "SELECT 1" 5 1000 nil)))
  (assert (search "json_each(to_json(returned_row))" (postgres::script "SELECT 1" 5 1000 nil t)))
  (expect-error "AS must be" (lambda () (postgres:select "dev" "SELECT 1" :as :plist)))
  (assert (search "withheld" (postgres::diagnose "something private")))
  ;; EXECUTE-APPROVED refuses unguarded or non-DML statements before any program runs.
  (expect-error "needs :EXPECT-ROWS" (lambda () (postgres:execute-approved "dev" "DELETE FROM t")))
  (dolist (case '(("DELETE FROM t" (1 1)) ("DELETE FROM t" (-1)) (("DELETE FROM t" "DELETE FROM u") (1))))
    (expect-error "EXPECT-ROWS" (lambda () (postgres:execute-approved "dev" (first case) :expect-rows (second case)))))
  (dolist (sql '("SELECT 1" "DELETE FROM t WHERE a = '\\\\'" "DELETE FROM t; DROP TABLE u" "DELETE FROM t -- x"))
    (expect-error "Each statement" (lambda () (postgres:execute-approved "dev" sql :expect-rows '(1)))))
  (expect-error "Environment" (lambda () (postgres:execute-approved "staging" "DELETE FROM t" :expect-rows '(1))))
  (let ((script (postgres::dml-script '("UPDATE t SET a = 1" "DELETE FROM u") '(3 0) 1000)))
    (assert (not (search "READ ONLY" script)))
    (assert (search "\\o /dev/null" script))
    (assert (search "SELECT :changed_1 = 3 AND :changed_2 = 0 AS approved \\gset" script))
    (assert (< (search "\\if :approved" script) (search "COMMIT;" script) (search "ROLLBACK;" script))))
  (let* ((root (uiop:ensure-directory-pathname
                (uiop:tmpize-pathname (uiop:subpathname (uiop:temporary-directory) "postgres-test"))))
         (bin (merge-pathnames "bin/" root)))
    (uiop:delete-file-if-exists (string-right-trim "/" (uiop:native-namestring root)))
    (ensure-directories-exist (merge-pathnames "repo/infrastructure/environments/dev/" root))
    (ensure-directories-exist bin)
    (write-program bin "terraform" *terraform*)
    (write-program bin "aws" *aws*)
    (write-program bin "psql" *psql*)
    (unwind-protect
         (let ((postgres::*bin* bin)
               (postgres::*password* "secret-pw")
               (postgres:*repository* (uiop:native-namestring (merge-pathnames "repo/" root))))
           (flet ((select (&rest args) (apply #'postgres:select "dev" args)))
             (let ((result (select "SELECT id FROM jobs" :max-rows 5)))
               (assert (eql 1 (jget result "rows" 0 "id")))
               (assert (every (lambda (step) (nth-value 1 (gethash step (jget result "timings"))))
                              '("terraform" "tunnel" "query")))
               (assert (search "SELECT id FROM jobs" (uiop:read-file-string (merge-pathnames "script.sql" bin))))
               (assert-stopped bin))
             ;; :AS :ALIST keeps the column order psql reports; the default stays hash tables.
             (flet ((select-output (output &rest args)
                      (flag bin "psql-output" output)
                      (unwind-protect (apply #'select "SELECT 1" args) (unflag bin "psql-output"))))
               (let ((result (select-output "{\"rows\":[[[\"b\",2],[\"a\",null]],[[\"b\",3],[\"a\",\"x\"]]],\"truncated\":true}"
                                            :as :alist)))
                 (assert (equal '((("b" . 2) ("a" . null)) (("b" . 3) ("a" . "x")))
                                (jget result "rows")))
                 (assert (eq t (jget result "truncated")))
                 (assert (nth-value 1 (gethash "query" (jget result "timings")))))
               (assert (null (jget (select-output "{\"rows\":[],\"truncated\":false}" :as :alist) "rows")))
               (let ((rows (jget (select-output "{\"rows\":[],\"truncated\":false}") "rows")))
                 (assert (and (vectorp rows) (zerop (length rows))))))
;; SELECT-TO-FILE writes a new 0600 file and returns no rows.
             (let* ((private (merge-pathnames "private/" root))
                    (open-dir (merge-pathnames "open/" root))
                    (link (merge-pathnames "link" root))
                    (file (uiop:native-namestring (merge-pathnames "result.json" private))))
               (ensure-directories-exist private)
               (ensure-directories-exist open-dir)
               (ensure-directories-exist (merge-pathnames "checkout/.git/" root))
               (ensure-directories-exist (merge-pathnames "checkout/sub/" root))
               (sb-posix:chmod (uiop:native-namestring (merge-pathnames "checkout/sub/" root)) #o700)
               (sb-posix:chmod (uiop:native-namestring private) #o700)
               (sb-posix:chmod (uiop:native-namestring open-dir) #o755)
               (sb-posix:symlink (string-right-trim "/" (uiop:native-namestring private))
                                 (uiop:native-namestring link))
               (let ((saved (postgres:select-to-file "dev" "SELECT id FROM jobs" file)))
                 (assert (= 1 (jget saved "rows")))
                 (assert (not (nth-value 1 (gethash "id" saved))))
                 (assert (= #o600 (logand #o777 (sb-posix:stat-mode (sb-posix:stat file)))))
                 (assert (eql 1 (jget (mentat-http:parse-json (uiop:read-file-string file))
                                      "rows" 0 "id"))))
               (dolist (case `(("already exists" ,file)
                               ("not owner-only" ,(merge-pathnames "r.json" open-dir))
                               ("symlink" ,(concatenate 'string (uiop:native-namestring link) "/r.json"))
                               ("Git checkout" ,(merge-pathnames "checkout/sub/r.json" root))
                               ("absolute" "relative.json")))
                 (expect-error (first case)
                               (lambda () (postgres:select-to-file "dev" "SELECT 1" (second case))))))
             ;; Outputs are read once, then cached.
             (let ((calls (terraform-calls bin)))
               (assert (= 7 calls))
               (let ((result (select "SELECT 1")))
                 (assert (= calls (terraform-calls bin)))
                 (assert (not (nth-value 1 (gethash "terraform" (jget result "timings")))))))
;; WITH-TUNNEL shares one tunnel between queries, and closes it.
             (let ((pids '()))
               (postgres:with-tunnel ("dev")
                 (dotimes (i 2)
                   (assert (not (nth-value 1 (gethash "tunnel" (jget (select "SELECT 1") "timings")))))
                   (push (plugin-pid bin) pids)))
               (assert (= 1 (length (remove-duplicates pids))))
               (assert-stopped bin))
             (expect-error "query exceeded"
                           (lambda ()
                             (postgres:with-tunnel ("dev")
                               (flag bin "psql-mode" "timeout")
                               (unwind-protect (select "SELECT 1") (unflag bin "psql-mode")))))
             (assert-stopped bin)
             (assert (equal "Seq Scan" (jget (select "SELECT 1" :explain t) "plan" 0 "Plan" "Node Type")))
             ;; EXECUTE-APPROVED returns counts on commit and signals them on rollback.
             (flet ((execute (output)
                      (flag bin "psql-output" output)
                      (unwind-protect
                           (postgres:execute-approved "dev" '("UPDATE t SET a = 1" "DELETE FROM u")
                                                      :expect-rows '(3 1))
                        (unflag bin "psql-output"))))
               (let ((result (execute "{\"committed\":true,\"changed\":[3,1]}")))
                 (assert (eq t (jget result "committed")))
                 (assert (eql 3 (jget result "statements" 0 "changed")))
                 (assert (eql 1 (jget result "statements" 1 "expected")))
                 (assert (search "DELETE FROM u" (uiop:read-file-string (merge-pathnames "script.sql" bin))))
                 (assert-stopped bin))
               (expect-error "verify: rolled back; changed 2, 1 rows where 3, 1 were expected"
                             (lambda () (execute "{\"committed\":false,\"changed\":[2,1]}")))
               (assert-stopped bin))
             (flag bin "psql-mode" "secret")
             (let ((condition (expect-error "query: unclassified"
                                            (lambda () (postgres:execute-approved "dev" "DELETE FROM t"
                                                                                  :expect-rows '(1))))))
               (assert (not (search "users_secret_9f" (princ-to-string condition)))))
             (unflag bin "psql-mode")
             ;; A plugin that ignores TERM is killed.
             (flag bin "stubborn")
             (select "SELECT 1")
             (assert-stopped bin)
             ;; Failures name the step and category, never the log or SQL.
             (flag bin "psql-mode" "timeout")
             (expect-error "query: query exceeded statement timeout" (lambda () (select "SELECT 1")))
             (assert-stopped bin)
             (flag bin "psql-mode" "secret")
             (let ((condition (expect-error "withheld" (lambda () (select "SELECT 1")))))
               (assert (not (search "users_secret_9f" (princ-to-string condition)))))
             ;; Cancelling, as the kernel does, stops psql and the stubborn tunnel.
             (flag bin "psql-mode" "slow")
             (uiop:delete-file-if-exists (merge-pathnames "script.sql" bin))
             (let* ((started (get-internal-real-time))
                    (repository postgres:*repository*)
                    (thread (sb-thread:make-thread
                             (lambda ()
                               (let ((postgres::*bin* bin) (postgres::*password* "secret-pw")
                                     (postgres:*repository* repository))
                                 (catch 'cancel (select "SELECT 1") :finished))))))
               (loop repeat 100 until (probe-file (merge-pathnames "script.sql" bin)) do (sleep 0.1))
               (sleep 0.3)
               (sb-thread:interrupt-thread thread (lambda () (throw 'cancel :cancelled)))
               (assert (eq :cancelled (sb-thread:join-thread thread)))
               (assert (< (- (get-internal-real-time) started) (* 10 internal-time-units-per-second)))
               (assert-stopped bin)
               (assert (string= "" (str:trim (mentat-kernel:run-command
                                              (list "pgrep" "-f" "sleep 31.5"))))))
             (unflag bin "stubborn")
             (unflag bin "psql-mode")
             ;; A tunnel failure drops the cache; the next call reads Terraform again.
             (let ((calls (terraform-calls bin)))
               (flag bin "tunnel-fails")
               (expect-error "tunnel: SSM target is not connected" (lambda () (select "SELECT 1")))
               (unflag bin "tunnel-fails")
               (select "SELECT 1")
               (assert (= (+ calls 7) (terraform-calls bin))))
             ;; Drop only this test's entries, not the kernel's real ones.
             (maphash (lambda (key value)
                        (declare (ignore value))
                        (when (equal (second key) postgres:*repository*)
                          (remhash key postgres::*cache*)))
                      postgres::*cache*)
             (flag bin "terraform-fails")
             (expect-error "Terraform is not initialized" (lambda () (select "SELECT 1")))
             (unflag bin "terraform-fails")))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))
  (format t "Postgres skill tests passed.~%"))
