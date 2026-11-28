;;; check-elisp.el --- Byte-compile changed configuration files -*- lexical-binding: t; -*-

(require 'bytecomp)
(require 'seq)
(require 'use-package)

(defun bob/check-changed-elisp ()
  "Byte-compile the changed Emacs Lisp files without loading the live init."
  (let ((files (seq-filter
                (lambda (file)
                  (and (file-regular-p file)
                       (or (equal file "init.org") (string-suffix-p ".el" file))))
                (split-string (or (getenv "MENTAT_CHANGED_FILES") "") "\n" t))))
    (when files
      (let* ((builds (if (file-directory-p "elpaca/builds")
                         (expand-file-name "elpaca/builds")
                       (expand-file-name "~/.emacs.d/elpaca/builds")))
             (load-path (append (mapcar #'expand-file-name
                                       '("modules" "modules/mentat"
                                         "modules/mentat/mentat-tools" "themes"
                                         "~/source/mentat"))
                                (seq-filter #'file-directory-p (directory-files builds t "\\`[^.]"))
                                load-path))
             (temp (make-temp-file "emacs-config-check-" t))
             (user-emacs-directory (file-name-as-directory temp))
             (use-package-ensure-function #'ignore)
             (byte-compile-dest-file-function
              (lambda (source)
                (expand-file-name (concat (file-name-nondirectory source) "c") temp)))
             (ok t))
        (unwind-protect
            (progn
              (require 'elpaca-use-package)
              ;; Accept Elpaca recipes without queuing or installing packages.
              (advice-add 'use-package-normalize/:ensure :override
                          #'elpaca-use-package--normalizer)
              ;; Also block installation requested directly by compile-time code.
              (dolist (command '(package-install package-install-file
                                 package-vc-install package-refresh-contents
                                 elpaca--enqueue))
                (advice-add command :override
                            (lambda (&rest _)
                              (error "Package installation is disabled during checks: %s"
                                     command))))
              (dolist (file files)
                (message "Checking %s" file)
                (unless
                    (byte-compile-file
                     (if (equal file "init.org")
                         (let ((org-file (expand-file-name file temp))
                               (el-file (expand-file-name "init-generated.el" temp)))
                           (require 'ob-tangle)
                           (copy-file file org-file)
                           (org-babel-tangle-file org-file el-file)
                           el-file)
                       file))
                  (setq ok nil))))
          (delete-directory temp t))
        (unless ok (kill-emacs 1))))))

;;; check-elisp.el ends here
