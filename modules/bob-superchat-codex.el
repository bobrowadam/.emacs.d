;;; bob-superchat-codex.el --- Chat through the Codex subscription -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'json)
(require 'superchat-llm)

(defconst bob/superchat-codex-provider "openai-codex")

(defun bob/superchat-codex--model-ids (original)
  "Use Codex's configured model, or call ORIGINAL for another provider."
  (if (equal superchat-llm-provider bob/superchat-codex-provider)
      '("default")
    (funcall original)))

(defun bob/superchat-codex--send (process method params &optional id)
  "Send METHOD with PARAMS and optional request ID to PROCESS."
  (process-send-string
   process (concat (json-serialize (append `((method . ,method) (params . ,params))
                                           (when id `((id . ,id))))) "\n")))

(cl-defun bob/superchat-codex--request (messages &key system model tools on-text on-done on-error)
  "Send MESSAGES to Codex with SYSTEM instructions, without TOOLS."
  (ignore tools)
  (let* ((model (or model superchat-llm-model "default"))
         (effort (and superchat-llm-reasoning (symbol-name superchat-llm-reasoning)))
         (exe (or (executable-find "codex") (user-error "Codex CLI is not on Emacs's PATH")))
         (abort (superchat-bridge-make-abort-signal))
         (handle (list :cancelled nil :finished nil :abort abort))
         (input (json-serialize
                 (vconcat (mapcar (lambda (msg)
                                    `((role . ,(symbol-name (plist-get msg :role)))
                                      (text . ,(or (plist-get msg :text) ""))))
                                  messages))))
         (instructions (concat "Reply with text only. Do not use tools. The user input is a JSON conversation transcript; answer its last message in context.\n\n" system))
         (directory (make-temp-file "superchat-codex-" t))
         (stderr (generate-new-buffer " *superchat-codex-stderr*"))
         (pending "") chunks process timer actual-model)
    (cl-labels
        ((finish ()
           (setf (plist-get handle :finished) t)
           (when timer (cancel-timer timer))
           (when (process-live-p process) (delete-process process))
           (kill-buffer stderr)
           (delete-directory directory))
         (fail (message &optional kind)
           (unless (plist-get handle :finished)
             (finish)
             (funcall on-error (list :message message :kind (or kind 'other)))))
         (receive (line)
           (let-alist (json-parse-string line :object-type 'alist)
             (cond
              (.error (fail (format "Codex rejected request %s (RPC code %s)" .id .error.code)))
              ;; Requests from Codex could ask for approval or external credentials.
              ((and .method .id) (fail "Codex requested an interaction in chat-only mode"))
              ((eql .id 1)
               (bob/superchat-codex--send process "initialized" (make-hash-table))
               (bob/superchat-codex--send process "account/read" '((refreshToken . :false)) 2))
              ((eql .id 2)
               (if (equal .result.account.type "chatgpt")
                   (bob/superchat-codex--send
                    process "thread/start"
                    (append `((cwd . ,directory) (ephemeral . t) (environments . [])
                              (modelProvider . "openai") (sandbox . "read-only")
                              (approvalPolicy . "never") (developerInstructions . ,instructions))
                            (unless (equal model "default") `((model . ,model))))
                    3)
                 (fail "Codex is not signed in with ChatGPT; run `codex login'")))
              ((eql .id 3)
               (setq actual-model .result.model)
               (bob/superchat-codex--send
                process "turn/start"
                (append `((threadId . ,.result.thread.id)
                          (input . [((type . "text") (text . ,input) (text_elements . []))]))
                        (when effort `((effort . ,effort))))
                4))
              ((equal .method "item/agentMessage/delta")
               (push .params.delta chunks)
               (when on-text (funcall on-text .params.delta)))
              ((equal .method "turn/completed")
               (cond
                ((not (equal .params.turn.status "completed"))
                 (fail (format "Codex turn %s" .params.turn.status)))
                ((null chunks) (fail "Codex returned no text" 'empty))
                (t (finish)
                   (funcall on-done (list :text (apply #'concat (nreverse chunks))
                                          :calls nil :model (or actual-model model))))))))))
      (condition-case err
          (let ((default-directory directory))
            (setq process
                  (make-process
                   :name "superchat-codex" :noquery t :connection-type 'pipe
                   :coding 'utf-8-unix :stderr stderr
                   :command (list exe "app-server" "--listen" "stdio://"
                                  "--disable" "shell_tool" "--disable" "plugins"
                                  "--disable" "apps" "--disable" "hooks"
                                  "-c" "web_search=\"disabled\"" "-c" "mcp_servers={}")
                   :sentinel (lambda (proc _event)
                               (unless (process-live-p proc)
                                 (fail "Codex App Server exited before finishing")))
                   :filter (lambda (_proc output)
                             (condition-case nil
                                 (progn
                                   (setq pending (concat pending output))
                                   (while (and (not (plist-get handle :finished))
                                               (string-match "\n" pending))
                                     (let ((line (substring pending 0 (match-beginning 0))))
                                       (setq pending (substring pending (match-end 0)))
                                       (receive line))))
                               (error (fail "Could not process the Codex App Server response"))))))
            (superchat-bridge-abort-signal-add-listener abort #'finish)
            (setq timer (run-at-time 600 nil (lambda () (fail "Codex timed out" 'timeout))))
            (bob/superchat-codex--send
             process "initialize" '((clientInfo . ((name . "superchat") (version . "1")))
                                    (capabilities . ((experimentalApi . t)))) 1))
        (error (finish) (signal (car err) (cdr err)))))
    handle))

(defun bob/superchat-codex--dispatch (original messages &rest args)
  "Send MESSAGES and ARGS to Codex, or call ORIGINAL for other providers."
  (apply (if (equal superchat-llm-provider bob/superchat-codex-provider)
             #'bob/superchat-codex--request
           original)
         messages args))

(advice-add 'superchat-llm-model-ids :around #'bob/superchat-codex--model-ids)
(add-function :around superchat-llm-request-function #'bob/superchat-codex--dispatch)

(provide 'bob-superchat-codex)
;;; bob-superchat-codex.el ends here
