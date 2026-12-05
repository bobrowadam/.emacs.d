;;; bob-gpu-snapshot.el --- Silent GPU glitch snapshots -*- lexical-binding: t; -*-

;; Record what Bmacs has rendered, plus decoration and window state, before any
;; message or redisplay-triggering UI, so a transient glitch survives capture.
(require 'cl-lib)
(require 'gpu)
(require 'pp)
(require 'seq)

(defconst bob/gpu-snapshot-directory "/tmp/gpu-glitch/"
  "Parent directory for timestamped snapshots.")

(defconst bob/gpu-snapshot-readme
  "Bmacs GPU glitch snapshot, saved by `bob/gpu-snapshot' (key C in Mentat).

frame-N-screen.png     What macOS showed in frame N's screen area when the key
                       was pressed, captured first.  Windows or overlays on top
                       of the frame appear too.  Compare the others with this.
frame-N-metal.png      Bmacs's Metal texture readback: text and cursor, without
                       Core Animation decoration layers.  Only the screen
                       image shows decorations; state.eld records them.
state.eld              Elisp plist: frame geometry and scale, windows, cursors,
                       child frames, and tracked plus untracked native
                       decorations (:untracked lists native IDs that Lisp lost).
                       Tracked :anchor gives window, start/end positions and
                       padding; :card identifies a Mentat outline or accent
                       by window, card key, layer and semantic style when known.
                       A nil style is the ordinary tool-card style.
                       Each window's :text-decorations places text decorations
                       on the buffer text they repeat: :row-y is where Emacs
                       laid that text out, :region-rect what
                       `gpu-decoration-region' measures now, and :sent-rect
                       what was last sent.  :context lists the layout properties
                       and overlays of the three lines above it.  UI callbacks
                       and application state are excluded; nested values and
                       display strings are bounded.
                       :drawn-rows lists the top of each row in the last
                       drawn glyph matrix, in frame pixels; it is nil when
                       that matrix was out of date.  :rows lists each
                       visible row as (START MEASURED-Y): its first buffer
                       position and its top as `gpu-decoration-region'
                       measures it now.  A correct MEASURED-Y is one of the
                       :drawn-rows.  Compare a decoration's :rect with these
                       to tell stale geometry from a wrong measurement.
                       :rows-complete is nil when the scan stopped at its
                       row or time limit.
"
  "README written into each snapshot directory.")

(defconst bob/gpu-snapshot--layout-properties
  '(face font-lock-face mouse-face display invisible line-spacing line-height
    composition before-string after-string line-prefix wrap-prefix priority window)
  "Properties relevant to the layout of a captured text region.")

(defun bob/gpu-snapshot--layout-value (value depth)
  "Copy diagnostic VALUE without following runtime objects beyond DEPTH.
Display strings retain layout properties for at most 2000 characters,
but not UI callbacks.  Nesting stops after 12 levels; runtime objects
are represented by their type instead of traversed."
  (cond
   ((> depth 12) :truncated)
   ((stringp value)
    (let* ((end (min (length value) 2000))
           (copy (substring-no-properties value 0 end))
           (position 0))
      (while (< position end)
        (let ((next (next-property-change position value end)))
          (set-text-properties
           position next
           (bob/gpu-snapshot--layout-properties
            (text-properties-at position value) (1+ depth))
           copy)
          (setq position next)))
      copy))
   ((or (null value) (symbolp value) (numberp value)) value)
   ((functionp value) :function)
   ((consp value)
    (cons (bob/gpu-snapshot--layout-value (car value) (1+ depth))
          (bob/gpu-snapshot--layout-value (cdr value) (1+ depth))))
   (t (list :object (type-of value)))))

(defun bob/gpu-snapshot--layout-properties (properties &optional depth)
  "Copy only layout PROPERTIES, excluding callbacks and application state.
DEPTH bounds nested property values, including self-referencing strings."
  (cl-loop for (property value) on properties by #'cddr
           when (memq property bob/gpu-snapshot--layout-properties)
           append (list property
                        (bob/gpu-snapshot--layout-value value (or depth 0)))))

(defun bob/gpu-snapshot--context (start end)
  "Describe layout properties and overlays from START to END."
  (list :properties
        (cl-loop for position = start then (next-char-property-change position end)
                 while (< position end)
                 collect (cons position
                               (bob/gpu-snapshot--layout-properties
                                (text-properties-at position))))
        :overlays
        (mapcar (lambda (overlay)
                  (list (overlay-start overlay) (overlay-end overlay)
                        (bob/gpu-snapshot--layout-properties
                         (overlay-properties overlay))))
                (overlays-in start end))))

(defun bob/gpu-snapshot--text-decorations (window)
  "Place WINDOW's buffer text decorations on the buffer text they repeat.
A text decoration, such as a shimmering label, must cover the text it
repeats.  Record where Emacs laid out each visible occurrence of that
text, what `gpu-decoration-region' measures for it now, and the layout
around it, so a misplaced decoration shows whether its geometry is
stale or measured wrongly."
  (let ((buffer (window-buffer window))
        (top (nth 1 (window-inside-pixel-edges window))))
    (with-current-buffer buffer
      (cl-loop
       for decoration in gpu--decorations
       for properties = (gpu--decoration-properties decoration)
       for text = (plist-get properties :text)
       when (and (eq (gpu--decoration-frame decoration) (window-frame window))
                 (eq (gpu--decoration-owner decoration) buffer)
                 (eq (plist-get properties :shape) 'text)
                 (stringp text) (not (string-empty-p text)))
       append
       (save-excursion
         (goto-char (window-start window))
         (cl-loop
          while (search-forward text (window-end window t) t)
          collect
          (let* ((start (match-beginning 0))
                 (end (match-end 0))
                 (posn (posn-at-point start window)))
            (list :id (gpu--decoration-id decoration) :start start :end end
                  :sent-rect (plist-get properties :rect)
                  :row-y (and posn (+ top (cdr (posn-x-y posn))))
                  :row-height (and posn (cdr (posn-object-width-height posn)))
                  :region-rect (car (ignore-errors
                                      (gpu-decoration-region window start end)))
                  :context (bob/gpu-snapshot--context
                            (save-excursion (goto-char start)
                                            (forward-line -3)
                                            (point))
                            end)))))))))

(defvar bob/gpu-snapshot-row-limit 200
  "Maximum number of rows recorded per window.")

(defvar bob/gpu-snapshot-row-seconds 0.25
  "Maximum time spent recording one window's rows.")

(defun bob/gpu-snapshot--rows (window)
  "Record where `gpu-decoration-region' measures WINDOW's visible rows now.
Return (:rows ROWS :rows-complete COMPLETE), where each row is
(START MEASURED-Y) in frame pixels.  Keep only numbers, and stop at
`bob/gpu-snapshot-row-limit' rows or `bob/gpu-snapshot-row-seconds',
so a large window cannot stall the capture."
  (let ((deadline (+ (float-time) bob/gpu-snapshot-row-seconds))
        (count 0)
        rows)
    (with-current-buffer (window-buffer window)
      (save-excursion
        (goto-char (window-start window))
        (let ((end (window-end window t)))
          (while (and (< (point) end)
                      (< count bob/gpu-snapshot-row-limit)
                      (< (float-time) deadline))
            ;; `posn-at-point' ignores a tall first row, so record only the
            ;; measurement and compare it with the drawn rows.
            (let ((start (point)))
              (push (list start
                          (nth 1 (car (ignore-errors
                                        (gpu-decoration-region window start start)))))
                    rows)
              (setq count (1+ count))
              (unless (= (vertical-motion 1 window) 1)
                (goto-char end))))
          (list :rows (nreverse rows) :rows-complete (>= (point) end)))))))

(defun bob/gpu-snapshot--drawn-rows (window)
  "Return the frame-pixel tops of WINDOW's rows in its last drawn matrix.
Include a partly visible last row.  Return nil when that matrix is out
of date."
  (pcase-let ((`(,_ ,top ,_ ,bottom) (window-inside-pixel-edges window)))
    (when-let* ((bottoms (mapcar #'cdr (window-lines-pixel-dimensions window nil nil t))))
      (seq-filter (lambda (y) (< y bottom))
                  (mapcar (lambda (y) (+ top y)) (cons 0 bottoms))))))

(defun bob/gpu-snapshot--window (window)
  "Describe WINDOW's geometry, point, cursor, and text decorations."
  (let* ((buffer (window-buffer window))
         (point (window-point window))
         (posn (and (pos-visible-in-window-p point window)
                    (posn-at-point point window))))
    (append
     (list :window (format "%s" window) :buffer (buffer-name buffer)
           :selected (eq window (selected-window))
           :edges (window-inside-pixel-edges window)
           :start (window-start window) :end (window-end window)
           :vscroll (window-vscroll window t) :point point
           :cursor-type (buffer-local-value 'cursor-type buffer)
           :cursor (and posn (list (posn-x-y posn) (posn-object-width-height posn)))
           :drawn-rows (bob/gpu-snapshot--drawn-rows window)
           :text-decorations (bob/gpu-snapshot--text-decorations window))
     (bob/gpu-snapshot--rows window))))

(defun bob/gpu-snapshot--card (decoration)
  "Return Mentat card identity for DECORATION, when available."
  (let ((owner (gpu--decoration-owner decoration)) result)
    (when (and (buffer-live-p owner)
               (boundp 'mentat--gpu-cards)
               (fboundp 'mentat--gpu-card-outline)
               (fboundp 'mentat--gpu-card-accent)
               (fboundp 'mentat--gpu-card-outline-geometry))
      (with-current-buffer owner
        (when (hash-table-p mentat--gpu-cards)
          (maphash
           (lambda (key card)
             (let ((layer (cond ((eq decoration (mentat--gpu-card-outline card)) 'outline)
                                ((eq decoration (mentat--gpu-card-accent card)) 'accent))))
               (when layer
                 (setq result (list :window (format "%s" (car key))
                                    :key (cdr key) :layer layer
                                    :style (nth 2 (car (mentat--gpu-card-outline-geometry card))))))))
           mentat--gpu-cards))))
    result))

(defun bob/gpu-snapshot--decorations (frame)
  "Describe tracked decorations on FRAME and any untracked native ones."
  (let* ((tracked (seq-filter (lambda (d) (eq (gpu--decoration-frame d) frame))
                              gpu--decorations))
         (ids (mapcar #'gpu--decoration-id tracked))
         (limit (+ 200 (apply #'max 0 ids))))
    (list :tracked
          (mapcar (lambda (d)
                    (list :id (gpu--decoration-id d)
                          :owner (format "%s" (gpu--decoration-owner d))
                          :anchor (list :window (and (gpu--decoration-window d)
                                                    (format "%s" (gpu--decoration-window d)))
                                        :start (and (gpu--decoration-start d)
                                                    (marker-position (gpu--decoration-start d)))
                                        :end (and (gpu--decoration-end d)
                                                  (marker-position (gpu--decoration-end d)))
                                        :padding (gpu--decoration-padding d))
                          :card (bob/gpu-snapshot--card d)
                          :properties (gpu--decoration-properties d)
                          :native (gpu--decoration-state (gpu--decoration-id d) frame)))
                  tracked)
          :untracked
          (cl-loop for id from 1 to limit
                   for state = (and (not (memq id ids))
                                    (gpu--decoration-state id frame))
                   when state collect (cons id state)))))

(defun bob/gpu-snapshot--screen (frame file)
  "Save the on-screen pixels of FRAME to FILE and return FILE, or nil.
Capture by region, because Bmacs's `window-id' is not a macOS window
number; overlapping windows and overlays appear as they do on screen."
  (pcase-let ((`(,left ,top ,right ,bottom) (frame-edges frame 'outer-edges)))
    (and (eq 0 (call-process "/usr/sbin/screencapture" nil nil nil "-x" "-R"
                             (format "%d,%d,%d,%d" left top (- right left) (- bottom top))
                             file))
         file)))

(defun bob/gpu-snapshot--frame (frame directory index screen)
  "Capture FRAME into DIRECTORY using INDEX, and return its state.
SCREEN is the on-screen capture already taken for FRAME."
  (let ((metal (expand-file-name (format "frame-%d-metal.png" index) directory)))
    (list :frame (format "%s" frame)
          :pixel-size (list (frame-pixel-width frame) (frame-pixel-height frame))
          :position (frame-position frame)
          :scale (frame-scale-factor frame)
          :monitor (assq-delete-all 'frames (frame-monitor-attributes frame))
          :screen screen
          :metal (and (ignore-errors (gpu-capture-frame metal frame)) metal)
          :transition (ignore-errors (gpu-transition-active-p frame))
          :windows (mapcar #'bob/gpu-snapshot--window (window-list frame t))
          :decorations (bob/gpu-snapshot--decorations frame))))

;;;###autoload
(defun bob/gpu-snapshot ()
  "Save screen pixels, a Metal readback and display state for a glitch.
The screen captures come first, before readbacks can trigger a redraw.
Copy a diagnostic handoff with a link to the snapshot directory to the
kill ring, and report the directory once everything is saved."
  (interactive)
  (let* ((directory (file-name-as-directory
                     (expand-file-name (format-time-string "%Y%m%d-%H%M%S")
                                       bob/gpu-snapshot-directory)))
         (frames (seq-filter (lambda (frame)
                               (and (frame-visible-p frame)
                                    (not (frame-parameter frame 'parent-frame))
                                    (gpu-decoration-supported-p frame)))
                             (frame-list)))
         (state (list :time (format-time-string "%FT%T%z")
                      :last-command last-command
                      :gpu-cursor-mode (bound-and-true-p gpu-cursor-mode)
                      :child-frames
                      (cl-loop for frame in (frame-list)
                               when (frame-parameter frame 'parent-frame)
                               collect (list (format "%s" frame)
                                             :visible (frame-visible-p frame)
                                             :position (frame-position frame)
                                             :size (list (frame-pixel-width frame)
                                                         (frame-pixel-height frame))))
                      :frames nil)))
    (make-directory directory t)
    (let ((screens (cl-loop for frame in frames
                            for index from 1
                            collect (bob/gpu-snapshot--screen
                                     frame (expand-file-name
                                            (format "frame-%d-screen.png" index)
                                            directory)))))
      (setq state (plist-put state :frames
                             (cl-loop for frame in frames
                                      for screen in screens
                                      for index from 1
                                      collect (bob/gpu-snapshot--frame
                                               frame directory index screen)))))
    ;; A non-string VISIT keeps `write-region' from echoing "Wrote ...".
    ;; Text and overlay properties can refer back to their containing objects.
    (let ((print-circle t))
      (write-region (pp-to-string state) nil
                    (expand-file-name "state.eld" directory) nil 'silent))
    (write-region bob/gpu-snapshot-readme nil
                  (expand-file-name "README.txt" directory) nil 'silent)
    (kill-new
     (format "Investigate this rendering glitch using the bmacs-glitch skill. Start with README.txt, the screen image, and state.eld in the [GPU snapshot](<%s>)."
             directory))
    (message "GPU snapshot saved to %s (handoff copied)" directory)))

(defvar bob/gpu-record-seconds 300
  "Default length of a `bob/gpu-record' recording, in seconds.")

(defvar bob/gpu-record--process nil
  "The running screen recording process, if any.")

;;;###autoload
(defun bob/gpu-record (&optional seconds)
  "Record SECONDS of the selected frame's screen to a video file with ffmpeg.
SECONDS defaults to `bob/gpu-record-seconds'; a numeric prefix argument
sets it.  Recording runs in the background.  Return the file, and report
it and put it on the kill ring once the recording is saved.  If a
recording is already running, stop it early instead; it is still saved."
  (interactive (list (and current-prefix-arg
                          (prefix-numeric-value current-prefix-arg))))
  (if (process-live-p bob/gpu-record--process)
      (progn (interrupt-process bob/gpu-record--process)
             (message "Stopping the screen recording...")
             nil)
    (bob/gpu-record--start seconds)))

(defun bob/gpu-record--screen ()
  "Return the ffmpeg screen index of the monitor showing the selected frame.
Assume ffmpeg numbers screens in the order Emacs lists monitors; both
start with the main display.  The order of other displays is untested."
  (or (cl-position-if (lambda (monitor)
                        (memq (selected-frame) (alist-get 'frames monitor)))
                      (display-monitor-attributes-list))
      0))

(defun bob/gpu-record--start (seconds)
  "Start recording SECONDS of the selected frame's screen and return the file.
Use ffmpeg rather than screencapture, because ffmpeg saves the video
when interrupted, while screencapture discards it."
  (let* ((seconds (or seconds bob/gpu-record-seconds))
         (directory (file-name-as-directory
                     (expand-file-name (format-time-string "%Y%m%d-%H%M%S")
                                       bob/gpu-snapshot-directory)))
         (file (expand-file-name "recording.mp4" directory)))
    (make-directory directory t)
    (setq bob/gpu-record--process
          (make-process
           :name "bob-gpu-record"
           ;; Select the screen by name; device numbers shift with cameras.
           :command (list "ffmpeg" "-y" "-hide_banner" "-loglevel" "error"
                          "-f" "avfoundation" "-framerate" "30"
                          "-capture_cursor" "1"
                          "-i" (format "Capture screen %d:none"
                                       (bob/gpu-record--screen))
                          "-t" (number-to-string seconds)
                          "-pix_fmt" "yuv420p" file)
           :noquery t
           :sentinel (lambda (process _event)
                       (unless (process-live-p process)
                         (if (file-exists-p file)
                             (progn (kill-new file)
                                    (message "Screen recording saved to %s (path copied)"
                                             file))
                           (message "Screen recording failed: %s exited with %d"
                                    (process-name process)
                                    (process-exit-status process)))))))
    (message "Recording the screen for %d seconds..." seconds)
    file))

(provide 'bob-gpu-snapshot)
;;; bob-gpu-snapshot.el ends here
