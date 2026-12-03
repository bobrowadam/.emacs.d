;;; bob-font-report.el --- Record face font fallback state -*- lexical-binding: t; -*-

;; Bmacs sometimes realizes styled faces such as `bold' with an unrelated
;; family (Academy Engraved LET, Tahoma) instead of the default font.  The
;; state that causes it is transient, so record it before anything clears
;; the face cache.
(require 'pp)
(require 'seq)

(defconst bob/font-report-directory "/tmp/font-fallback/"
  "Directory for timestamped font fallback reports.")

(defconst bob/font-report-faces
  '(default bold italic bold-italic mode-line mode-line-inactive header-line
            mentat-footer-face)
  "Faces whose realized fonts the report records, when defined.")

(defun bob/font-report--font-name (face frame)
  "Return the font name of FACE on FRAME for ASCII, or nil."
  (and (facep face) (face-font face frame ?H)))

(defun bob/font-report--props (font)
  "Return FONT's matching properties as an alist."
  (mapcar (lambda (key) (cons key (font-get font key)))
          '(:family :foundry :weight :slant :width :spacing :registry
                    :size :dpi :adstyle :avgwidth)))

(defun bob/font-report--probe (frame family lax)
  "Realize a bold face on FRAME with `face-font-lax-matched-attributes' LAX.
FAMILY is the expected family.  Return the realized font name."
  (let ((face-font-lax-matched-attributes lax))
    (clear-face-cache t)
    (make-face 'bob/font-report-bold)
    (set-face-attribute 'bob/font-report-bold frame :weight 'bold)
    (let ((name (face-font 'bob/font-report-bold frame ?H)))
      (list :lax lax :font name
            :matches (and name (string-search family name) t)))))

(defun bob/font-report ()
  "Save the current face font state to `bob/font-report-directory'.
Run it while styled faces show the wrong family.  The passive state is
recorded first; the matching probes that follow clear the face cache."
  (interactive)
  (let* ((frame (selected-frame))
         (default-font (face-attribute 'default :font frame))
         (family (face-attribute 'default :family frame))
         (file (expand-file-name
                (format-time-string "%Y%m%d-%H%M%S.eld")
                bob/font-report-directory))
         (state
          (list
           :time (format-time-string "%FT%T%z")
           :emacs-version emacs-version
           :build (list emacs-build-time
                        (bound-and-true-p emacs-repository-version))
           :uptime (emacs-uptime)
           :lax face-font-lax-matched-attributes
           :inhibit-compacting-font-caches inhibit-compacting-font-caches
           :font-backend (frame-parameter frame 'font-backend)
           :frame-font (frame-parameter frame 'font)
           :default-attributes
           (seq-filter (lambda (cell)
                         (memq (car cell) '(:family :foundry :width :height
                                                    :weight :slant)))
                       (face-all-attributes 'default frame))
           :default-font (and (fontp default-font)
                              (bob/font-report--props default-font))
           :faces (mapcar (lambda (face)
                            (cons face (bob/font-report--font-name face frame)))
                          bob/font-report-faces)
           :family-fonts (mapcar #'font-xlfd-name
                                 (list-fonts (font-spec :family family)))
           :find-font
           (mapcar (lambda (spec)
                     (cons spec
                           (let ((font (find-font
                                        (apply #'font-spec :family family
                                               spec))))
                             (and font (font-xlfd-name font)))))
                   '(() (:weight bold) (:weight bold :spacing 100)
                     (:weight bold :spacing 100 :registry iso10646-1)))))
         (lax face-font-lax-matched-attributes))
    (make-directory bob/font-report-directory t)
    ;; Write the passive state before probing, in case a probe clears the
    ;; bad state or fails.
    (with-temp-file file (pp state (current-buffer)))
    (unwind-protect
        (let ((probes
               (mapcar (lambda (value)
                         (bob/font-report--probe frame family value))
                       (delete-dups
                        (list t lax '(:weight :slant :width :registry)
                              '(:weight :slant :width :registry
                                        :spacing))))))
          (with-temp-file file
            (pp (append state (list :probes probes
                                    :after (mapcar
                                            (lambda (face)
                                              (cons face
                                                    (bob/font-report--font-name
                                                     face frame)))
                                            bob/font-report-faces)))
                (current-buffer))))
      (setq face-font-lax-matched-attributes lax)
      (clear-face-cache t))
    (kill-new file)
    (message "Font report saved to %s (path copied)" file)
    file))

(provide 'bob-font-report)
;;; bob-font-report.el ends here
