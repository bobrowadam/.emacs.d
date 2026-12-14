;;; bob-mentat-prose.el --- Prompt prose sources -*- lexical-binding: t -*-

(require 'bob-prose-completion)

(defvar bob/mentat-prose-word-project-score 80)
(defvar bob/mentat-prose-word-known-project-bonus 5)

(defun bob/mentat-prose-word-candidates (prefix context)
  "Add frequency and project candidates for Mentat PREFIX and CONTEXT."
  (let* ((project-words (make-hash-table :test #'equal))
         (data (bob/prose-word-completion--frequency-data))
         (frequencies (and data (plist-get data :frequencies)))
         candidates)
    (dolist (buffer
             (bob/prose-word-completion--project-file-buffers
              (plist-get context :project-root)))
      (with-current-buffer buffer
        (dolist (word
                 (bob/prose-word-completion--bucket-words-in-buffer
                  prefix bob/prose-word-completion-project-buffer-max-chars))
          (let* ((normalized (downcase word))
                 (existing (gethash normalized project-words)))
            (when (or (null existing)
                      (bob/prose-word-completion--ordinary-titlecase-p word)
                      (not (bob/prose-word-completion--ordinary-titlecase-p
                            existing)))
              (puthash normalized word project-words))))))
    (maphash
     (lambda (normalized word)
       (push (list :word word
                   :score (if (and frequencies
                                   (gethash normalized frequencies))
                              bob/mentat-prose-word-known-project-bonus
                            bob/mentat-prose-word-project-score)
                   :source 'project
                   :annotation " project")
             candidates))
     project-words)
    (when data
      (let ((added 0))
        (catch 'done
          (dolist (word
                   (bob/prose-word-completion--bucket-words
                    (plist-get data :buckets) prefix))
            (when (string-prefix-p prefix word t)
              (push (list :word word
                          :score (+ 60
                                    (bob/prose-word-completion--frequency-score
                                     word))
                          :source 'frequency
                          :annotation " word")
                    candidates)
              (setq added (1+ added))
              (when (>= added 200)
                (throw 'done nil))))))
      (when (and (not (string-suffix-p "s" prefix t))
                 (gethash (downcase prefix) frequencies))
        (push (list :word (concat prefix "s") :score 40 :source 'plural
                    :annotation " plural")
              candidates)))
    candidates))

(defun bob/mentat-prose-word-candidate-score (candidate prefix)
  "Score merged Mentat CANDIDATE for PREFIX with a mild length cost."
  (- (plist-get candidate :score)
     (max 0 (- (length (plist-get candidate :word))
               (length prefix)))))

(defun bob/mentat-word-corrections (word _context)
  (bob/prose-word-corrections word))

(provide 'bob-mentat-prose)
