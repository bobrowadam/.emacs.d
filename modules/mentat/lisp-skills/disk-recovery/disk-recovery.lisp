(defpackage #:disk-recovery
  (:use #:cl)
  (:import-from #:mentat-kernel #:emacs-eval #:run-command)
  (:import-from #:mentat-http #:jget #:obj #:parse-json)
  (:export #:inspect #:recover)
  (:shadow #:inspect)
  (:documentation
   "Inspect first. Bob must explicitly approve exact irreversible RECOVER targets:
:MENTAT-DIAGNOSTICS (regular inactive captures older than 48h), :NEOMACS-BUILD (preserve
verified installed runtimes), :HUGGINGFACE-MODEL (named cache only), :MINIKUBE-IMAGES or
:MINIKUBE-CACHE (inside existing Minikube container only). No personal files or service
restarts. Allow 600s per call, one slow prune at a time. Inspect after partial failure or
timeout before retrying.

Once Bob approves cleanup, be aggressive: he keeps no important Docker data. Also prune
unused host Docker images, build cache and unused volumes, and minikube images and cache.
Keep only what rebuilding needs: the `minikube` volume and container, images in use, and
running containers outside the local environment (ask first). Mention anything that looks
irreplaceable before dropping it. Bradwell `task dev` prunes minikube only when it runs.

Docker reclaimable space may include shared layers. Distinguish missing CLI, paused Desktop
(check stderr even on success) and unhealthy daemon. Ask Bob to resume; recover host space
first if APFS exhaustion blocks startup. Diagnose before separately approved restarts.
Check live Minikube BuildKit GC, not worktree settings."))

(in-package #:disk-recovery)

(defun home (path)
  (namestring (merge-pathnames path (user-homedir-pathname))))

(defun live-diagnostic-state ()
  ;; Return a JSON string from Emacs, then decode its printed representation.
  (parse-json
   (parse-json
    (emacs-eval
     "(progn
        (require 'subr-x)
        (require 'mentat-diagnostics)
        (json-serialize
         (list :directory (expand-file-name mentat-diagnostic-capture-directory)
               :active (vconcat
                        (delq nil (mapcar #'mentat--diagnostic-recorder-file
                                          (hash-table-values mentat--diagnostic-recorders)))))))"))))

(defun command (args timeout)
  (handler-case
      (multiple-value-bind (out err exit)
          (sb-ext:with-timeout timeout (run-command args))
        (obj "status" "exit" "exit_code" exit "stdout" (str:trim out) "stderr" (str:trim err)))
    (sb-ext:timeout () (obj "status" "timeout"))
    (error (e) (obj "status" "error" "stderr" (princ-to-string e)))))

(defun successful-p (result)
  (eql (jget result "exit_code") 0))

(defun free-kib (result)
  (when (successful-p result)
    (let* ((line (second (str:lines (jget result "stdout"))))
           (columns (and line (cl-ppcre:split "\\s+" (str:trim line)))))
      (and (fourth columns) (ignore-errors (parse-integer (fourth columns)))))))

(defun directory-kib (result)
  (when (successful-p result)
    (apply #'obj
           (loop for line in (str:lines (jget result "stdout"))
                 for captures = (nth-value 1 (cl-ppcre:scan-to-strings "^([0-9]+)[ \\t]+(.+)$" line))
                 when captures append (list (aref captures 1) (parse-integer (aref captures 0)))))))

(defun snapshot (state)
  (let* ((paths (remove-if-not #'probe-file
                               (list (jget state "directory") (home "source/neomacs/target/")
                                     (home ".cache/huggingface/hub/")
                                     (home "Library/Containers/com.docker.docker/"))))
         (df (command '("df" "-Pk" "/System/Volumes/Data") 15))
         (du (and paths (command (list* "du" "-sk" paths) 90)))
         (checks (obj "df" df "du" du
                      "docker-info" (command '("docker" "info" "--format" "{{.ServerVersion}}") 20)
                      "docker-usage" (command '("docker" "system" "df") 25)
                      "minikube-usage" (command '("docker" "exec" "minikube" "docker" "system" "df") 35)
                      "minikube-gc" (command '("docker" "exec" "minikube" "docker" "buildx" "inspect") 35)
                      "minikube-status" (command '("minikube" "status") 35))))
    (obj "available_kib" (free-kib df) "directory_kib" (directory-kib du) "checks" checks)))

(defun inspect ()
  "Inspect macOS free space, known disk consumers, Docker and Minikube without changes."
  (unless (member :darwin *features*) (error "Disk recovery supports macOS only."))
  (snapshot (live-diagnostic-state)))

(defun lstat (path)
  (handler-case (sb-posix:lstat (string-right-trim "/" path))
    (sb-posix:syscall-error (e)
      (unless (= (sb-posix:syscall-errno e) sb-posix:enoent) (error e)))))

(defun file-kind-p (path predicate)
  (let ((stat (lstat path)))
    (and stat (funcall predicate (sb-posix:stat-mode stat)))))

(defun directory-p (path) (file-kind-p path #'sb-posix:s-isdir))
(defun regular-p (path) (file-kind-p path #'sb-posix:s-isreg))

(defun points-to-p (link file)
  (and (file-kind-p link #'sb-posix:s-islnk) (probe-file link) (probe-file file)
       (equal (truename link) (truename file))))

(defun directory-entries (path)
  ;; Use native directory entries instead of a wildcard, to include dotfiles
  ;; and avoid resolving symlink children before building the rm arguments.
  (let ((directory (sb-posix:opendir path)))
    (unwind-protect
         (loop for entry = (sb-posix:readdir directory)
               until (sb-alien:null-alien entry)
               for name = (sb-posix:dirent-name entry)
               unless (member name '("." "..") :test #'string=)
               collect (concatenate 'string path name))
      (sb-posix:closedir directory))))

(defun runtime-paths (target app dev-app)
  (let* ((release (concatenate 'string target "release/"))
         (binary (concatenate 'string release "neomacs"))
         (fast-dev (concatenate 'string target "fast-dev/"))
         (dev (concatenate 'string fast-dev "neomacs"))
         (keep-dev (points-to-p dev-app dev)))
    (unless (and (directory-p target) (directory-p release) (regular-p binary)
                 (progn (sb-posix:access binary sb-posix:x-ok) t) (points-to-p app binary))
      (error "Neomacs release app/runtime cannot be verified; refusing cleanup."))
    (when (or (and (probe-file dev-app) (not keep-dev))
              (and keep-dev (not (and (directory-p fast-dev) (regular-p dev)))))
      (error "Neomacs Dev app/runtime cannot be verified; refusing cleanup."))
    (append (remove-if (lambda (path) (or (string= path (string-right-trim "/" release))
                                         (and keep-dev (string= path (string-right-trim "/" fast-dev)))))
                       (directory-entries target))
            (remove binary (directory-entries release) :test #'string=)
            (when keep-dev (remove dev (directory-entries fast-dev) :test #'string=)))))

(defun model-path (model)
  (unless (and (stringp model) (cl-ppcre:scan "\\A[A-Za-z0-9][A-Za-z0-9._-]*/[A-Za-z0-9][A-Za-z0-9._-]*\\z" model))
    (error "MODEL must be one exact Org/Repo name."))
  (let* ((hub (home ".cache/huggingface/hub/"))
         (path (concatenate 'string hub "models--" (str:replace-all "/" "--" model))))
    (unless (and (directory-p hub) (directory-p path))
      (error "Specified Hugging Face cache does not exist or is a symlink."))
    path))

(defun diagnostic-arguments (state)
  (let ((dir (jget state "directory")))
    (unless (directory-p dir) (error "Mentat diagnostics directory is unavailable."))
    (append (list "find" (string-right-trim "/" dir) "-maxdepth" "1" "-type" "f"
                  "-name" "mentat-diagnostic-v1-*.jsonl" "-mmin" "+2880")
            (loop for path across (jget state "active")
                  when (stringp path) append (list "!" "-path" path))
            '("-delete"))))

(defun recovery-plan (targets state model)
  (loop for target in targets
        for step = (ecase target
                     (:mentat-diagnostics (list 120 (diagnostic-arguments state)))
                     (:neomacs-build
                      (let ((paths (runtime-paths (home "source/neomacs/target/")
                                                  "/Applications/Neomacs.app/Contents/MacOS/neomacs-bin"
                                                  (home "Applications/Neomacs Dev.app/Contents/MacOS/neomacs-bin"))))
                        (when paths (list 300 (list* "rm" "-rf" "--" paths)))))
                     (:huggingface-model (list 180 (list "rm" "-rf" "--" (model-path model))))
                     (:minikube-images (list 180 '("sh" "-c" "exec docker exec minikube docker image prune -a -f >/dev/null")))
                     (:minikube-cache (list 300 '("sh" "-c" "exec docker exec minikube docker builder prune -a -f >/dev/null"))))
        when step collect (cons target step)))

(defun recover (targets &key model)
  "Clean only the explicitly approved TARGETS; return before/after and step outcomes.
MODEL is required exactly for :HUGGINGFACE-MODEL. Stop on failure, possibly
leaving partial effects. Refuse a failed host check or an unhealthy Docker daemon."
  (unless (member :darwin *features*) (error "Disk recovery supports macOS only."))
  (unless (and (consp targets) (= (length targets) (length (remove-duplicates targets)))
               (every (lambda (target) (member target '(:mentat-diagnostics :neomacs-build
                                                       :huggingface-model :minikube-images :minikube-cache)))
                      targets))
    (error "TARGETS must be distinct supported cleanup names."))
  (unless (eq (not (null model)) (not (null (member :huggingface-model targets))))
    (error "MODEL is required exactly when :HUGGINGFACE-MODEL is selected."))
  (let* ((before (inspect))
         (docker (jget before "checks" "docker-info"))
         (results nil) (failed nil))
    (unless (jget before "available_kib") (error "Host free-space check failed; refusing cleanup."))
    (when (and (intersection targets '(:minikube-images :minikube-cache))
               (not (and (successful-p docker) (not (str:blankp (jget docker "stdout")))
                         (str:blankp (jget docker "stderr")))))
      (error "Docker is paused or unavailable; refusing cleanup."))
    (loop for (target timeout arguments) in (recovery-plan targets (live-diagnostic-state) model)
          for result = (command arguments timeout)
          do (push (obj "target" (string-downcase target) "result" result) results)
          unless (successful-p result) do (setf failed target) (loop-finish))
    (obj "before" before "after" (inspect) "steps" (coerce (nreverse results) 'vector)
         "stopped_on" (and failed (string-downcase failed)))))
