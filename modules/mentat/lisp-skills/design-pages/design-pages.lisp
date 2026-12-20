;;;; design-pages.lisp --- Local HTML design pages with in-page feedback

(defpackage #:design-pages
  (:use #:cl)
  (:export #:serve #:stop)
  (:documentation "Show Bob a design or architecture as a local HTML page whose
comments arrive in the owning session as his prompts.

1. Check facts, such as process ancestry with ps, before stating them.
2. Write one self-contained file, such as /tmp/TOPIC/index.html: inline
   CSS and SVG, light and dark, and one
   <section data-section=\"Title\"> per option.  Draw boxes and arrows in
   inline SVG; tag the recommended option.
3. SERVE the file for (session-id) and open the URL with open.  SERVE
   adds the comment widget, so the page needs no script.
4. Screenshot with headless Chrome (--headless=new --window-size=1000,2600
   --screenshot=PNG URL) and read the PNG only after that call returns.
   Move SVG labels that cross box edges or arrows: put short words in
   gaps, split long ones over two lines.
5. Don't post a test comment yourself: it becomes a prompt in your own
   session.  Say the send path is untested until Bob's first comment.

Comments arrive as \"[Design page question on \\\"Title\\\"]\" with any quoted
text; they queue as follow-ups while busy.  The token header
stops other sites posting prompts into the session: a custom header forces
a CORS preflight the server never approves."))

(in-package #:design-pages)

(defvar *server* nil "The running acceptor, or NIL.")
(defvar *page* nil "Plist of :FILE, :SESSION and :TOKEN for the served page.")

(defparameter *widget*
  (asdf:system-relative-pathname "design-pages" "templates/feedback-widget.html")
  "The comment widget SERVE injects before </body>.")

(defun replace-all (string old new)
  (with-output-to-string (s)
    (loop with len = (length old)
          for start = 0 then (+ pos len)
          for pos = (search old string :start2 start)
          do (write-string string s :start start :end (or pos (length string)))
          while pos do (write-string new s))))

(defun page-html (file token)
  "Return FILE's HTML with the comment widget for TOKEN before </body>."
  (let ((html (uiop:read-file-string file))
        (widget (replace-all (uiop:read-file-string *widget*) "__DP_TOKEN__" token)))
    (if (search "</body>" html)
        (replace-all html "</body>" (concatenate 'string widget "</body>"))
        (concatenate 'string html widget))))

(defun feedback-prompt (kind section quote text)
  "Return the prompt for a comment of KIND on SECTION quoting QUOTE."
  (with-output-to-string (s)
    (format s "[Design page ~a~@[ on \"~a\"~]]~%"
            (if (equal kind "feedback") "feedback" "question")
            (and (plusp (length section)) section))
    (when (plusp (length quote))
      (dolist (line (uiop:split-string quote :separator '(#\Newline)))
        (format s "> ~a~%" line))
      (terpri s))
    (write-string text s)))

(defun submit (session prompt)
  "Submit PROMPT to SESSION's live Mentat view as Bob's prompt, queued as a
follow-up when busy.  Return \"prompt\" or \"follow-up\"."
  (string-trim
   "\""
   (mentat-kernel:emacs-eval
    (format nil "(let ((view (mentat--open-live-view ~s)) (ok (lambda (&rest _) nil)))
  (unless view (error \"Mentat session not live\"))
  (if (equal \"idle\" (mentat--buffer-status view))
      (progn (mentat--buffer-submit view ~s nil ok ok) \"prompt\")
    (mentat--buffer-queue view 'follow-up ~:*~s nil ok ok)
    \"follow-up\"))" session prompt))))

(defun json-reply (code plist)
  (setf (hunchentoot:return-code*) code
        (hunchentoot:content-type*) "application/json")
  (com.inuoe.jzon:stringify (alexandria:plist-hash-table plist :test 'equal)))

(defun handle-feedback (request)
  (unless (equal (hunchentoot:header-in :x-mentat-token request) (getf *page* :token))
    (return-from handle-feedback (json-reply 403 '("error" "bad token"))))
  (let* ((data (com.inuoe.jzon:parse (hunchentoot:raw-post-data :request request :force-text t)))
         (field (lambda (k)
                  (let ((v (and (hash-table-p data) (gethash k data))))
                    (if (stringp v) v ""))))
         (text (string-trim '(#\Space #\Tab #\Newline) (funcall field "text"))))
    (if (zerop (length text))
        (json-reply 400 '("error" "empty comment"))
        (json-reply 200 (list "delivery"
                              (submit (getf *page* :session)
                                      (feedback-prompt (funcall field "kind") (funcall field "section")
                                                       (funcall field "quote") text)))))))

(defclass acceptor (hunchentoot:acceptor) ())

(defmethod hunchentoot:acceptor-dispatch-request ((a acceptor) request)
  (let ((method (hunchentoot:request-method request))
        (path (hunchentoot:script-name request)))
    (handler-case
        (cond ((and (eq method :get) (equal path "/"))
               (setf (hunchentoot:content-type*) "text/html; charset=utf-8")
               (page-html (getf *page* :file) (getf *page* :token)))
              ((and (eq method :post) (equal path "/feedback"))
               (handle-feedback request))
              (t (json-reply 404 '("error" "not found"))))
      (error (e) (json-reply 500 (list "error" (princ-to-string e)))))))

(defun stop ()
  "Stop the design page server if it is running."
  (when *server*
    (hunchentoot:stop *server*)
    (setf *server* nil)))

(mentat-kernel:define-skill-helper serve (file session &key (port 8791))
  "Serve HTML FILE at http://127.0.0.1:PORT/ with a comment widget whose
comments become prompts in Mentat SESSION, and return the URL.  Replaces any
page already served.  Only this machine can connect, and each send must
carry a fresh per-page token embedded in the page."
  (stop)
  (setf *page* (list :file (uiop:native-namestring file) :session session
                     :token (format nil "~36r~36r"
                                    (random (expt 2 64) (make-random-state t))
                                    (random (expt 2 64) (make-random-state t))))
        *server* (hunchentoot:start
                  (make-instance 'acceptor :address "127.0.0.1" :port port
                                           :access-log-destination nil)))
  (format nil "http://127.0.0.1:~d/" port))
