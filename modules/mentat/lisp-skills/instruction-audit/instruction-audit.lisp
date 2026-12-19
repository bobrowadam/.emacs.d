(defpackage "INSTRUCTION-AUDIT"
  (:use "CL")
  (:export "CHECK")
  (:documentation "Audit for stale callers, contradictory rules and corrections appended beside obsolete
advice. For one reply read turn.md first; for broad checks read corpus.md. Run CHECK,
confirm each hit in context. Compare keywords with SB-INTROSPECT:FUNCTION-LAMBDA-LIST
(positional values may be keywords). Search repo paths via git ls-files, including service
roots and symlink targets. Distinguish native tools from executables, Hermes from Pi.

Read whole corpus. Compare commit, merge, approval and delegation rules side by side.
Search negative corrections, fix callers and restate positive rule once. Flag memory
duplicating fixed guidance.

Report before edits: urgent failures, appended corrections, duplication, consistent areas.
Link files and fence replacement text. Ask Bob before applying; follow skill-authoring for
private skills, ordinary edits elsewhere.

Place shell-tool guidance in Pi's global AGENTS.md: agents call native bash and RUN-COMMAND
without reading docstrings. Bob prefers stating a fact (\"rg is available for shell
commands\") over a flat rule, which misfires where the old tool fits better. List only
tools agents wouldn't assume; omit ubiquitous ones and alternate variants (GNU g-prefixed)
that blur which tool to use."))

(in-package "INSTRUCTION-AUDIT")

(defun emacs-names (files)
  "Return the backquoted Mentat and Bob Emacs names in FILES, each with the
first FILE:LINE naming it."
  (let ((names (make-hash-table :test #'equal)))
    (dolist (file files)
      (loop for line in (uiop:read-file-lines file)
            for number from 1
            do (cl-ppcre:do-register-groups (name) ("`\\(?((?:mentat|bob)[-/][\\w/-]*\\w)(?=[`'\\s)])" line)
                 (unless (gethash name names)
                   (setf (gethash name names) (format nil "~A:~D" (uiop:native-namestring file) number))))))
    names))

(defun undefined-in-emacs (names)
  "Return those of NAMES that Emacs defines as no function, variable or face."
  (when names
    (let ((*read-eval* nil))
      (read-from-string
       (mentat-kernel:emacs-eval
        (format nil "(mapcar #'symbol-name (seq-remove (lambda (s) (or (fboundp s) (boundp s) (facep s))) '(~{~A~^ ~})))"
                names))))))

(defun check ()
  "Print step 2's mechanical hits across SKILL-AUTHORING:INSTRUCTION-FILES as
FILE:LINE: MESSAGE, then the lint findings of each skill in Bob's roots."
  (let* ((files (skill-authoring:instruction-files))
         (names (emacs-names files)))
    (loop for (file line message) in (skill-authoring:stale-references-in files)
          do (format t "~A:~D: ~A~%" file line message))
    (dolist (name (undefined-in-emacs (sort (loop for name being the hash-keys of names collect name)
                                            #'string<)))
      (format t "~A: Emacs defines no ~A.~%" (gethash name names) name))
    (loop for name being the hash-keys of mentat-kernel::*skill-files* using (hash-value asd)
          when (some (lambda (root) (uiop:subpathp (truename asd) root)) (skill-authoring:writable-roots))
            do (dolist (line (uiop:split-string (with-output-to-string (*standard-output*)
                                                  (skill-authoring:lint name))
                                                :separator '(#\Newline)))
                 (when (and (search " [" line) (not (search "[unknown-" line)))
                   (format t "~A~%" line)))))
  (values))
