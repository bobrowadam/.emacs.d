;;;; tests.lisp --- Offline tests for design-pages

(defpackage #:design-pages-tests
  (:use #:cl)
  (:export #:run-tests))

(in-package #:design-pages-tests)

(defun check (expected actual)
  (assert (equalp expected actual) () "Expected ~S, got ~S." expected actual))

(defun test-prompt ()
  (check (format nil "[Design page question on \"Costs\"]~%> a~%> b~%~%Why?")
         (design-pages::feedback-prompt "question" "Costs" (format nil "a~%b") "Why?"))
  (check "[Design page feedback]
Good." (design-pages::feedback-prompt "feedback" "" "" "Good.")))

(defun post (url token body)
  (multiple-value-bind (reply code)
      (drakma:http-request (concatenate 'string url "feedback") :method :post
                           :content-type "application/json" :content body
                           :additional-headers (and token `(("X-Mentat-Token" . ,token))))
    (list code (if (stringp reply) reply (flexi-streams:octets-to-string reply)))))

(defun test-server ()
  ;; The page gets the widget and token; sends need the token and text, and
  ;; a valid one reaches SUBMIT with the session and formatted prompt.
  (let* ((file (uiop:tmpize-pathname #p"/tmp/design-pages-test.html"))
         (saved (fdefinition 'design-pages::submit))
         (submitted nil))
    (unwind-protect
         (progn
           (with-open-file (s file :direction :output :if-exists :supersede)
             (write-string "<html><body><section data-section=\"A\">x</section></body></html>" s))
           (setf (fdefinition 'design-pages::submit)
                 (lambda (session prompt) (push (list session prompt) submitted) "prompt"))
           (let* ((url (design-pages:serve file "s1" :port 18791))
                  (token (getf design-pages::*page* :token))
                  (page (drakma:http-request url)))
             (assert (search token page))
             (assert (< (search "dp-composer" page) (search "</body>" page)))
             (check 403 (first (post url nil "{\"text\":\"hi\"}")))
             (check 403 (first (post url "wrong" "{\"text\":\"hi\"}")))
             (check 400 (first (post url token "{\"text\":\"  \"}")))
             (check 200 (first (post url token "{\"kind\":\"feedback\",\"section\":\"A\",\"text\":\"ok\"}")))
             (check (list (list "s1" (format nil "[Design page feedback on \"A\"]~%ok")))
                    submitted)))
      (design-pages:stop)
      (setf (fdefinition 'design-pages::submit) saved)
      (uiop:delete-file-if-exists file))))

(defun run-tests ()
  (test-prompt)
  (test-server)
  t)
