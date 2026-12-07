;;;; review.lisp --- Present review findings locally in Bob's Emacs

(in-package #:github)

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

(defun present-review (operations &key speak)
  "Validate OPERATIONS and present them in Bob's Emacs, optionally with speech.
Each operation is a plist of one finding:

  (present-review
   '((:file \"src/main.ts\" :line 12 :name \"Missing check\"
      :start-line 10 :end-line 14 :description \"Why it matters\"
      :symbols (\"load\") :narration \"Explain the finding\")))

FILE is relative to the calling worktree; START-LINE <= LINE <= END-LINE.
Return the number presented.  Signal an error if an operation is invalid or
Emacs cannot present it.  Nothing is submitted to GitHub."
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
