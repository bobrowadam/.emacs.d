;;;; tests.lisp --- Offline tests for the review-workers skill

(defpackage #:review-workers-tests
  (:use #:cl)
  (:import-from #:mentat-http #:jget #:obj #:to-json)
  (:export #:run-tests))

(in-package #:review-workers-tests)

(defun log-of (&rest events)
  "Return an event log of EVENTS with a stray non-JSON line, as a CLI writes it."
  (format nil "warning: not JSON~%~{~A~%~}" (mapcar #'to-json events)))

(defun codex-message (text)
  (obj "type" "item.completed" "item" (obj "type" "agent_message" "text" text)))

(defun run-tests ()
  (let ((lead "{\"findings\":[{\"severity\":\"High\",\"path\":\"a.ts\",\"line\":3}]}"))
    ;; Codex: the last agent message wins, and in it the last fenced block.
    (let ((leads (review-workers::extract-leads
                  :codex (log-of (codex-message "{\"findings\":[]}")
                                 (codex-message (format nil "Example: ```json~%{\"findings\":[]}~%```~%Final:~%```json~%~A~%```" lead))
                                 (obj "type" "turn.completed")))))
      (assert (= 1 (length leads)))
      (assert (equal "a.ts" (jget (aref leads 0) "path"))))
    ;; Pi: the last assistant message, unfenced, falls back to the outermost braces.
    (assert (= 1 (length (review-workers::extract-leads
                          :pi (log-of (obj "type" "message_end"
                                           "message" (obj "role" "assistant"
                                                          "content" (vector (obj "type" "text" "text" (format nil "Here: ~A done" lead)))))
                                      (obj "type" "agent_end"))))))
    ;; Claude: the result event carries the reply.
    (assert (= 1 (length (review-workers::extract-leads
                          :claude (log-of (obj "type" "result" "is_error" nil "result" lead))))))
    ;; Progress lines name tool calls and replies.
    (assert (equal '("Read src/a.ts" "› Looking.")
                   (review-workers::progress
                    :claude (obj "type" "assistant"
                                 "message" (obj "content" (vector (obj "type" "tool_use" "name" "Read"
                                                                       "input" (obj "file_path" "src/a.ts"))
                                                                  (obj "type" "text" "text" "Looking.")))))))
    (assert (equal '("$ rg -n foo")
                   (review-workers::progress
                    :codex (obj "type" "item.started"
                                "item" (obj "type" "command_execution" "command" "/bin/zsh -lc 'rg -n foo'"))))))
  (multiple-value-bind (leads error)
      (review-workers::extract-leads
       :claude (log-of (obj "type" "result" "is_error" t "result" "rate limited")))
    (assert (null leads))
    (assert (search "rate limited" error)))
  (multiple-value-bind (leads error)
      (review-workers::extract-leads :codex (log-of (codex-message "No issues.")))
    (assert (null leads))
    (assert (search "No JSON" error)))
  ;; A session without a buffer takes its model from the last model change.
  (uiop:with-temporary-file (:stream out :pathname file :direction :output)
    (format out "~A~%~A~%~A~%"
            (to-json (obj "type" "model_change" "provider" "anthropic" "modelId" "old"))
            (to-json (obj "type" "message" "text" "\"type\":\"model_change\""))
            (to-json (obj "type" "model_change" "provider" "openai-codex" "modelId" "new")))
    :close-stream
    (assert (equal "openai-codex/new" (review-workers::transcript-model file))))
  (assert (null (review-workers::transcript-model "/nonexistent/transcript.jsonl")))
  ;; A focus reaches the prompt; without one the prompt has no focus section.
  (assert (search "Look for over-defensive code."
                  (review-workers::prompt "/w" "abc" "def" '("a.ts") "diff" "Look for over-defensive code.")))
  (assert (not (search "focus on" (review-workers::prompt "/w" "abc" "def" '("a.ts") "diff"))))
  t)
