(defpackage #:code-review
  (:use #:cl)
  (:import-from #:mentat-kernel #:emacs-eval #:session-directory)
  (:import-from #:mentat-http #:obj #:to-json)
  (:export #:present)
  (:documentation
   "Present completed review findings locally in Bob's Emacs; never submit a review.

  (code-review:present
   '((:file \"src/main.ts\" :line 12 :name \"Missing check\"
      :start-line 10 :end-line 14 :description \"Why it matters\"
      :symbols (\"load\") :narration \"Explain the finding\")))

Use paths and line numbers from inspected source. Pass :SPEAK T only when
Bob explicitly requests narration."))

(in-package #:code-review)

(defun review-operation (operation)
  (destructuring-bind (&key file line name start-line end-line description symbols narration)
      operation
    (flet ((textp (value) (and (stringp value) (plusp (length value)))))
      (unless (and (every #'textp (list file name description narration))
                   (every (lambda (n) (typep n '(integer 1)))
                          (list start-line line end-line))
                   (<= start-line line end-line)
                   (listp symbols) (every #'textp symbols))
        (error "Invalid review operation: ~S" operation)))
    (obj "file" (namestring (merge-pathnames file (session-directory)))
         "line" line "name" name "start_line" start-line "end_line" end-line
         "description" description "symbols" (coerce symbols 'vector)
         "narration" narration)))

(defun present (operations &key speak)
  "Validate OPERATIONS and present them in Bob's Emacs, optionally with speech.
File paths are relative to the calling worktree. Return the number presented.
Signal an error if an operation is invalid or Emacs cannot present it."
  (check-type operations cons)
  (check-type speak boolean)
  (let ((payload (to-json (map 'vector #'review-operation operations))))
    (emacs-eval
     (format nil "(progn
       (require 'bob-code-review)
       (let ((operations (json-parse-string ~A :object-type 'plist :array-type 'list)))
         (dolist (operation operations)
           (let ((file (plist-get operation :file)))
             (unless (and (file-regular-p file) (file-readable-p file))
               (user-error \"Not a readable review file: %s\" file))))
         (bob-code-review-present operations nil ~A)))"
             (to-json payload) (if speak "t" "nil")))
    (length operations)))
