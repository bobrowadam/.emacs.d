;;; bob-background-sounds.el --- Control macOS Background Sounds -*- lexical-binding: t; -*-

;;; Commentary:

;; Control macOS Background Sounds from Emacs.  The settings live in
;; the `com.apple.ComfortSounds' defaults domain.  To apply external
;; changes, stop the `heard' accessibility agent and let launchd
;; relaunch it.  System Integrity Protection blocks `launchctl
;; kickstart' here.
;;
;; Choosing a sound runs a Shortcuts shortcut, named by
;; `bob/background-sounds-shortcut', that passes its text input to the
;; "Change Background Sound" action.  Shortcuts downloads sounds that
;; are not yet installed.

;;; Code:

(defgroup bob-background-sounds nil
  "Control macOS Background Sounds."
  :group 'external)

(defcustom bob/background-sounds-shortcut "Set Background Sound"
  "Name of the shortcut that changes the Background Sound.
The shortcut must pass its text input to \"Change Background Sound\"."
  :type 'string)

(defconst bob/background-sounds-names
  '("Balanced Noise" "Bright Noise" "Dark Noise" "Ocean" "Rain" "Stream"
    "Night" "Fire" "Babble" "Steam" "Airplane" "Boat" "Bus" "Train"
    "Rain On Roof" "Quiet Night")
  "Background Sound names as macOS shows them.")

(defconst bob/background-sounds-domain "com.apple.ComfortSounds"
  "Defaults domain for macOS Background Sounds.")

(defvar bob/background-sounds--reload-timer nil
  "Pending reload after a volume adjustment.")

(defun bob/background-sounds--run (program &rest args)
  "Run PROGRAM with ARGS and return its trimmed output.
Signal an error when PROGRAM exits with a nonzero status."
  (with-temp-buffer
    (let ((status (apply #'call-process program nil t nil args)))
      (unless (eql status 0)
        (error "%s failed: %s" program (string-trim (buffer-string))))
      (string-trim (buffer-string)))))

(defun bob/background-sounds--reload ()
  "Restart the Background Sounds agent if it is running."
  (when bob/background-sounds--reload-timer
    (cancel-timer bob/background-sounds--reload-timer)
    (setq bob/background-sounds--reload-timer nil))
  (with-temp-buffer
    (let* ((status (call-process "killall" nil t nil "heard"))
           (output (string-trim (buffer-string))))
      ;; An on-demand agent can be absent or between restarts.
      (unless (or (eql status 0)
                  (and (eql status 1)
                       (equal output "No matching processes belonging to you were found")))
        (error "killall heard failed (%s): %s" status output)))))

(defun bob/background-sounds-enabled-p ()
  "Return non-nil when macOS Background Sounds are on."
  (equal (ignore-errors
           (bob/background-sounds--run
            "defaults" "read" bob/background-sounds-domain
            "comfortSoundsEnabled"))
         "1"))

(defun bob/background-sounds-set (enable)
  "Turn macOS Background Sounds on when ENABLE is non-nil, else off."
  (bob/background-sounds--run
   "defaults" "write" bob/background-sounds-domain
   "comfortSoundsEnabled" "-bool" (if enable "true" "false"))
  (bob/background-sounds--reload)
  (message "Background Sounds %s" (if enable "on" "off")))

;;;###autoload
(defun bob/background-sounds-on ()
  "Turn macOS Background Sounds on."
  (interactive)
  (bob/background-sounds-set t))

;;;###autoload
(defun bob/background-sounds-off ()
  "Turn macOS Background Sounds off."
  (interactive)
  (bob/background-sounds-set nil))

;;;###autoload
(defun bob/background-sounds-toggle ()
  "Toggle macOS Background Sounds."
  (interactive)
  (bob/background-sounds-set (not (bob/background-sounds-enabled-p))))

(defun bob/background-sounds--adjust-volume (delta)
  "Adjust Background Sounds volume by DELTA percentage points."
  (let* ((value (ignore-errors
                  (bob/background-sounds--run
                   "defaults" "read" bob/background-sounds-domain "relativeVolume")))
         (old (if value (round (* 100 (string-to-number value))) 50))
         (new (max 0 (min 100 (+ old delta)))))
    (unless (= old new)
      (bob/background-sounds--run
       "defaults" "write" bob/background-sounds-domain "relativeVolume"
       "-float" (format "%.2f" (/ new 100.0)))
      ;; Don't restart playback for every keystroke in a repeat sequence.
      (when bob/background-sounds--reload-timer
        (cancel-timer bob/background-sounds--reload-timer))
      (setq bob/background-sounds--reload-timer
            (run-at-time 0.4 nil #'bob/background-sounds--reload)))
    (message "Background Sounds volume: %d%%" new)))

(defun bob/background-sounds-volume-up ()
  "Raise Background Sounds volume by five percentage points."
  (interactive)
  (bob/background-sounds--adjust-volume 5))

(defun bob/background-sounds-volume-down ()
  "Lower Background Sounds volume by five percentage points."
  (interactive)
  (bob/background-sounds--adjust-volume -5))

(defvar-keymap bob/background-sounds-volume-repeat-map
  :repeat t
  "+" #'bob/background-sounds-volume-up
  "-" #'bob/background-sounds-volume-down)

;;;###autoload
(defun bob/background-sounds-choose (sound)
  "Change the macOS Background Sound to SOUND."
  (interactive
   (list (completing-read "Background Sound: "
                          bob/background-sounds-names nil t)))
  (let ((input (make-temp-file "background-sound" nil ".txt")))
    (write-region sound nil input nil 'silent)
    (make-process
     :name "background-sounds-choose"
     :buffer (generate-new-buffer " *background-sounds-choose*")
     :command (list "shortcuts" "run" bob/background-sounds-shortcut
                    "--input-path" input)
     :sentinel
     (lambda (process _event)
       (unless (process-live-p process)
         (delete-file input)
         (let ((buffer (process-buffer process)))
           (if (eql (process-exit-status process) 0)
               (message "Background Sound: %s" sound)
             (message "Background Sound shortcut failed: %s"
                      (string-trim (with-current-buffer buffer
                                     (buffer-string)))))
           (kill-buffer buffer)))))))

(provide 'bob-background-sounds)
;;; bob-background-sounds.el ends here
