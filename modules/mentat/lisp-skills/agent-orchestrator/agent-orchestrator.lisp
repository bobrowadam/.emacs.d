(defpackage #:agent-orchestrator
  (:use #:cl)
  (:export #:latest-reply #:sweep-worktrees #:dispatch)
  (:documentation
   "Coordinate within Bob's focus. Clarify unclear scope. Keep implementation, debugging,
review and substantial validation in separate task sessions. Don't duplicate, steer,
reparent or silently create issues. Preserve work, transcripts and Bob's view.

Read (doc 'sessions), project workflow and applicable references before acting. Dispatch
via DISPATCH or the project starter. Follow role ownership for PRs; delegate authorized
reviews. A report is read-only. Approval is specific; require authorization for merges,
cleanup and restarts unless role policy grants it. Pi reloads need separate approval.

Read dispatch before delegation, decisions before asking Bob, status-and-reporting for
status, session-recovery on missing or failed replies, ui-handoffs for UI,
pr-review-dispatch for reviews, parentage before wrapping up a session. Before
merging read validation-and-integration and activation-and-cleanup. After merges, task completion and before status, sweep-worktrees.
Verify incomplete approved cleanup and report other leftovers by class. Never assume merged
means live."))

(in-package #:agent-orchestrator)

(defun assistant-text (record)
  "Return the joined text parts of RECORD's assistant message, or NIL."
  (let ((message (and (hash-table-p record) (gethash "message" record))))
    (when (and (hash-table-p message)
               (equal (gethash "role" message) "assistant"))
      (let* ((content (gethash "content" message))
             (text (if (stringp content)
                       content
                       (with-output-to-string (out)
                         (loop for part across content
                               when (and (hash-table-p part)
                                         (equal (gethash "type" part) "text"))
                                 do (write-string (gethash "text" part) out))))))
        (when (string/= "" (string-trim '(#\Space #\Tab #\Newline) text))
          text)))))

(defun latest-reply (source &key (max-chars 1500))
  "Return the last non-empty assistant text in SOURCE's transcript, prefixed
with its timestamp, or NIL when there is none. Text longer than MAX-CHARS
keeps its first and last halves around a [...] line, because replies end
with their questions and outcome.
SOURCE is a session ID or an absolute JSONL path. When SESSIONS:READ-TRANSCRIPT
reports an ambiguous transcript, pass one of the paths it lists: a session
that moved checkouts has one transcript per directory."
  (let* ((file (if (uiop:absolute-pathname-p source)
                   source
                   (gethash "session_file"
                            (sessions:read-transcript source :max-records 1))))
         (latest nil))
    (with-open-file (in file)
      (loop for line = (read-line in nil)
            while line
            when (search "\"assistant\"" line)
              do (let* ((record (ignore-errors (com.inuoe.jzon:parse line)))
                        (text (assistant-text record)))
                   (when text
                     (setf latest (cons (gethash "timestamp" record) text))))))
    (when latest
      (destructuring-bind (time . text) latest
        (format nil "[~a] ~a" time
                (if (<= (length text) max-chars)
                    text
                    (let ((half (floor max-chars 2)))
                      (concatenate 'string (subseq text 0 half)
                                   (format nil "~%[...]~%")
                                   (subseq text (- (length text) half))))))))))

(defun git-lines (directory &rest args)
  "Return the output lines of git ARGS run in DIRECTORY, or NIL on failure."
  (multiple-value-bind (output error-output status)
      (uiop:run-program (list* "git" "-C" (namestring directory) args)
                        :output :string :error-output :string :ignore-error-status t)
    (declare (ignore error-output))
    (when (zerop status)
      (remove "" (uiop:split-string output :separator '(#\Newline))
              :test #'string=))))

(mentat-kernel:define-skill-helper sweep-worktrees (repository &key (main "main"))
  "Classify every linked worktree of REPOSITORY against local branch MAIN.
Read-only. Return a list of plists, one per worktree, with :PATH, :BRANCH,
:CLASS, :UNMERGED (the count of commits git cherry finds missing from
MAIN), :DIRTY (the count of changed or untracked paths), :AGE of the last commit and :SESSIONS, a list
of (name session-id live) registered in that directory. :CLASS is :MERGED
when nothing is unmerged or dirty, else :UNMERGED or :DIRTY (dirty wins).
A fresh task branch with no
commits also reads :MERGED; a live session in :SESSIONS marks it active.
A squash-merged branch still reads :UNMERGED, because git cherry can't
match a squash commit: check the branch's PR state with gh pr list --head
before calling it unfinished."
  (let ((worktrees '()) (path nil))
    (dolist (line (git-lines repository "worktree" "list" "--porcelain"))
      (cond ((uiop:string-prefix-p "worktree " line)
             (setf path (subseq line 9)))
            ((uiop:string-prefix-p "branch refs/heads/" line)
             (push (cons path (subseq line 18)) worktrees))
            ((string= line "detached")
             (push (cons path nil) worktrees))))
    (loop for (dir . branch) in (rest (reverse worktrees))
          for unmerged = (if branch
                             (count-if (lambda (l) (uiop:string-prefix-p "+" l))
                                       (git-lines repository "cherry" main branch))
                             0)
          for dirty = (length (git-lines dir "status" "--porcelain"))
          collect (list :path dir :branch branch
                        :class (cond ((plusp dirty) :dirty)
                                     ((plusp unmerged) :unmerged)
                                     (t :merged))
                        :unmerged unmerged :dirty dirty
                        :age (first (git-lines dir "log" "-1" "--format=%cr"))
                        :sessions (map 'list
                                       (lambda (row)
                                         (list (gethash "name" row)
                                               (gethash "session_id" row)
                                               (gethash "live" row)))
                                       (sessions:list-sessions :directory dir))))))

(defun worktree-directory (repository branch)
  (uiop:native-namestring
   (merge-pathnames (format nil ".worktrees/~A/" (substitute #\- #\/ branch))
                    (uiop:ensure-directory-pathname repository))))

(defun same-directory-p (a b)
  (equal (string-right-trim "/" a) (string-right-trim "/" b)))

(mentat-kernel:define-skill-helper dispatch (repository branch name handoff &key model thinking)
  "Start task child NAME on BRANCH in a worktree of REPOSITORY's main checkout
and send it HANDOFF, with MODEL and THINKING when given. Reuse the worktree
if it exists. When a live child of this session named NAME already works in
that directory, return its row instead of creating a duplicate, so a retry
after an error is safe. Return the SESSIONS:CREATE result or the existing
child row, both hash tables with session_id."
  (let ((directory (worktree-directory repository branch)))
    (unless (probe-file directory)
      (worktree:create repository branch))
    (or (find-if (lambda (row)
                   (and (gethash "live" row)
                        (equal name (gethash "name" row))
                        (same-directory-p directory (gethash "directory" row))))
                 (sessions:list-children (mentat-kernel:session-id)))
        (apply #'sessions:create directory
               :parent (mentat-kernel:session-id) :name name :handoff handoff
               (append (and model (list :model model))
                       (and thinking (list :thinking thinking)))))))
