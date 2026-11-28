(defpackage #:code-navigation
  (:use #:cl)
  (:import-from #:mentat-kernel #:emacs-eval #:session-directory)
  (:import-from #:mentat-http #:to-json)
  (:export #:codegraph)
  (:documentation
   "Query Bob's persistent local CodeGraph index when text search is insufficient.

  (code-navigation:codegraph :status)
  (code-navigation:codegraph :search :query \"functionName\")
  (code-navigation:codegraph :context :query \"moduleName\" :directory worktree)

Inspect freshness in every response and read affected files directly. Queries
are read-only and do not force a sync. Use :START and :STOP only at Bob's
request. Starting creates an ignored index if absent; stopping keeps it."))

(in-package #:code-navigation)

(defun codegraph (operation &key query (directory (session-directory)))
  "Run OPERATION (:START, :STATUS, :SEARCH, :CONTEXT or :STOP) in DIRECTORY.
Return the printed Emacs reply. Search and context need QUERY. Signal on
failure or timeout. Canceling the wait does not undo a start or stop."
  (check-type operation (member :start :status :search :context :stop))
  (when (member operation '(:search :context)) (check-type query string))
  (let ((key (emacs-eval "(intern (symbol-name (gensym \"code-navigation-\")))"))
        (limit (if (eq operation :start) 305 30)))
    (unwind-protect
         (progn
           (emacs-eval
            (format nil "(progn
              (require 'codegraph (expand-file-name \"modules/codegraph.el\" user-emacs-directory))
              (let* ((key '~A) (root ~A) (operation ~A)
                     (starter (if (equal operation \"stop\") (bob/codegraph-stop root)
                                (bob/codegraph-request root operation ~A))))
                (funcall starter
                         (apply-partially #'set key)
                         (apply-partially #'put key 'error)
                         (apply-partially #'put key 'cancel))
                nil))"
                    key (to-json (namestring (merge-pathnames directory (session-directory))))
                    (to-json (string-downcase operation)) (if query (to-json query) "nil")))
           (loop with deadline = (+ (get-internal-real-time) (* limit internal-time-units-per-second))
                 for reply = (emacs-eval
                              (format nil "(cond ((get '~A 'error) (error \"%s\" (get '~A 'error)))
                                                 ((boundp '~A) (symbol-value '~A)) (t :waiting))"
                                      key key key key))
                 unless (string= reply ":waiting") return reply
                 when (> (get-internal-real-time) deadline) do (error "CodeGraph timed out")
                 do (sleep 0.2)))
      (ignore-errors
        (emacs-eval
         (format nil "(let* ((key '~A) (cancel (get key 'cancel)))
                        (when cancel (funcall cancel))
                        (unintern key) nil)" key))))))
