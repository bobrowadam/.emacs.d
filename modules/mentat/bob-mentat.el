;;; bob-mentat.el --- Mentat configuration -*- lexical-binding: t; -*-

;;; Commentary:
;; Configuration and small integrations for Mentat, the Emacs interface to Pi.

;;; Code:

(require 'ansi-color)
(require 'auth-source)
(require 'seq)
(require 'subr-x)
(require 'transient)

(defun bob/mentat--azure-eu-api-key ()
  "Read the Azure EU API key from auth-source."
  (let* ((entry (car (auth-source-search
                     :host "credits-eu-resource.services.ai.azure.com"
                     :require '(:secret) :max 1)))
         (secret (plist-get entry :secret)))
    (if (functionp secret) (funcall secret) secret)))

(defun bob/mentat--read-agent-instructions-file (file)
  "Read and trim Mentat agent instructions FILE."
  (cond
   ((not (file-exists-p file))
    (error "Missing Mentat agent instructions file: %s" file))
   ((not (file-readable-p file))
    (error "Unreadable Mentat agent instructions file: %s" file))
   (t
    (with-temp-buffer
      (condition-case err
          (insert-file-contents file)
        (error
         (error "Unable to read Mentat agent instructions file %s: %s"
                file (error-message-string err))))
      (let ((instructions (string-trim (buffer-string))))
        (if (string-empty-p instructions)
            (error "Empty Mentat agent instructions file: %s" file)
          instructions))))))

(defun bob/mentat-load-agent-and-common-instructions (agent)
  "Load role-specific and shared instructions for Mentat AGENT."
  (let* ((directory (file-name-directory
                     (or load-file-name
                         (symbol-file
                          'bob/mentat-load-agent-and-common-instructions))))
         (files (mapcar (lambda (name)
                          (expand-file-name (format "agents/%s.md" name)
                                            directory))
                        (list agent "common"))))
    (mapconcat #'bob/mentat--read-agent-instructions-file files "\n\n")))

(defvar mentat--buffer-model-provider)
(declare-function bob/elpaca-package-dir "init-generated" (package))
(declare-function fnm-auto-use-mode "fnm" (&optional arg))
(declare-function mentat-extension-status "mentat" (extension))
(declare-function mentat--register-extension "mentat-extensions" (name source tools))
(declare-function mentat-reset-extensions "mentat-extensions" ())
(declare-function mentat-reset-subagent-definitions "mentat" ())
(declare-function mentat--register-subagent "mentat" (&rest args))
(declare-function mentat-refresh-mode-lines "mentat" ())
(declare-function mentat-footer-mode "mentat-footer" (&optional arg))
(declare-function mentat-gpu-cards-mode "mentat-gpu-cards" (&optional arg))
(declare-function gpu-decoration-supported-p "mtlfns.m" (&optional frame))
(declare-function gpu-enable-for-frame "mtlfns.m" (frame))

(defun bob/mentat-enable-gpu-frame (frame)
  "Enable card-capable Metal rendering on graphical NS FRAME."
  (when (and (eq (framep frame) 'ns)
             (fboundp 'gpu-decoration-supported-p)
             (not (gpu-decoration-supported-p frame)))
    (condition-case err
        (gpu-enable-for-frame frame)
      (error (message "Mentat GPU rendering unavailable: %s"
                      (error-message-string err))))))

(defun bob/mentat-enable-gpu-cards ()
  "Enable quiet GPU cards, retaining normal borders on other backends."
  (when (fboundp 'gpu-decoration-supported-p)
    (mentat-gpu-cards-mode 1)))

(defun bob/mentat-enable-footer ()
  "Enable the atomic footer in a Mentat conversation buffer."
  (mentat-footer-mode 1))

(defun bob/mentat-prompt-disable-corfu-auto ()
  "Open Corfu in Mentat prompts only on request."
  (setq-local corfu-auto nil))

(defvar jinx--dicts)
(declare-function jinx--load-module "jinx" ())
(declare-function jinx--load-dicts "jinx" ())
(declare-function jinx--mod-suggest "jinx" (dict word))
(declare-function jinx--word-valid-p "jinx" (word))

(defun bob/mentat-word-corrections (word _context)
  "Return Jinx corrections for misspelled WORD in suggestion order."
  (require 'jinx)
  (jinx--load-module)
  (jinx--load-dicts)
  (unless (jinx--word-valid-p word)
    (seq-take
     (apply #'append
            (mapcar (lambda (dict) (jinx--mod-suggest dict word)) jinx--dicts))
     10)))

(defun bob/mentat-initialize-fnm ()
  "Load FNM and select the Node environment used by Mentat."
  (unless (featurep 'fnm)
    (when-let* ((directory (bob/elpaca-package-dir "fnm")))
      (add-to-list 'load-path directory))
    (require 'fnm))
  (fnm-auto-use-mode 1))

(defmacro bob/mentat-define-subagent (name instructions &rest properties)
  "Define Mentat subagent NAME with explicit INSTRUCTIONS and PROPERTIES.

INSTRUCTIONS is evaluated when the declaration runs.  PROPERTIES are literal
Mentat subagent properties."
  (declare (indent 2) (debug (symbol form &rest form)))
  `(mentat--register-subagent
    ',name
    (append ',properties (list :instructions ,instructions))))

(bob/mentat-initialize-fnm)

(transient-define-prefix bob/mentat-codex-menu ()
  "Open Codex controls."
  ["Codex"
   ("s" "Show usage" (lambda ()
                       (interactive)
                       (mentat-run-extension-command "/codex")))
   ("R" "Reset usage" (lambda ()
                        (interactive)
                        (mentat-run-extension-command "/codex reset")))])

(defun bob/mentat-capture-audio (&optional seconds)
  "Capture voice audio diagnostics, collecting SECONDS after the report.
SECONDS defaults to the extension's window; a numeric prefix argument
sets it."
  (interactive (list (and current-prefix-arg
                          (prefix-numeric-value current-prefix-arg))))
  (mentat-run-extension-command
   (string-trim (format "/mentat-voice diagnose %s" (or seconds "")))))

(defvar bob/mentat-work-claude-directory nil
  "Claude config directory for Work, or nil for the default login.")

(defun bob/mentat-select-work-claude-account (account)
  "Select the Claude login for new or reloaded Work sessions."
  (interactive
   (list (completing-read "Work Claude account: " '("First" "Second") nil t)))
  (setq bob/mentat-work-claude-directory
        (when (equal account "Second")
          (expand-file-name "~/.claude-work-2")))
  (message "Claude account %s selected for new or reloaded Work sessions" account))

(defun bob/mentat-claude-bridge-login ()
  "Sign in to Claude for Claude Bridge in a chosen Mentat profile.
Use the profile's environment and set USER explicitly, so Claude stores
the login under the Keychain account that the bridge reads."
  (interactive)
  (require 'term)
  (let* ((directory (mentat--profile-read-directory))
         (process-environment
          (mentat-process--environment
           (cons (cons "USER" (user-real-login-name))
                 (mentat--profile-option directory :environment nil))))
         (buffer (make-term (format "claude-login %s"
                                    (mentat--profile-name-for-directory directory))
                            "claude" nil "auth" "login" "--claudeai")))
    (with-current-buffer buffer
      (term-mode)
      (term-char-mode))
    (pop-to-buffer buffer)))

(transient-define-prefix bob/mentat-capture-menu ()
  "Capture diagnostics from the current Mentat session."
  [["Capture"
    ("s" "Snapshot" bob/gpu-snapshot)
    ("v" "Video" bob/gpu-record)
    ("a" "Audio" bob/mentat-capture-audio)]
   ["RPC recording"
    ("r" (lambda ()
           (if (mentat--diagnostic-capture-wanted-p (current-buffer))
               "Stop (reload)"
             "Record (reload)"))
     mentat-diagnostic-toggle-session-capture)
    ("o" "Open capture" mentat-diagnostic-open-current-capture)
    ("x" (lambda ()
           (format "Delete saved (%d)"
                   (length (remove (mentat--diagnostic-capture-file t)
                                   (mentat--diagnostic-current-session-captures)))))
     mentat-diagnostic-delete-session-captures)
    ("X" "Delete all saved" mentat-diagnostic-delete-all-captures)]])

(defconst bob/mentat-deferred-tools
  '("hindsight_remember" "hindsight_reflect"
    "session_create" "session_reload"
    "session_change_directory" "session_close"
    "session_kill" "voice_stop"
    "subagent" "subagent_progress")
  "Rarely used tools that codemode finds on demand instead of declaring.")

(defconst bob/mentat-profile-tools
  '("emacs_read"
    "emacs_read_buffer"
    "emacs_edit"
    "emacs_write"
    "emacs_grep"
    "emacs_find"
    "emacs_ls"
    "emacs_run_process"
    "emacs_eval_elisp"
    "emacs_eval_async"
    "emacs_elisp_call"
    "hindsight_recall"
    "hindsight_remember"
    "hindsight_reflect"
    "subagent"
    "subagent_progress"
    "ledger_recall"
    "ledger_search"
    "ledger_retrieve"
    "session_list"
    "session_search"
    "session_read"
    "session_search_history"
    "session_create"
    "session_message"
    "session_reload"
    "session_change_directory"
    "session_close"
    "session_kill"
    "codemode"
    "voice_stop")
  "Active Pi tools for Work and the orchestrator profiles.")

(defconst bob/mentat-work-environment
  `(("CLAUDE_CONFIG_DIR" . ,(lambda () bob/mentat-work-claude-directory))
    ("MENTAT_LEDGER_RETRIEVAL" . "on-demand")
    ("AZURE_OPENAI_BASE_URL" . "https://credits-eu-resource.services.ai.azure.com/openai/v1")
    ("AZURE_OPENAI_API_KEY" . ,#'bob/mentat--azure-eu-api-key))
  "Environment shared by the Work profiles: Work's accounts and on-demand
ledger retrieval.")

(use-package mentat
  :demand t
  :ensure nil
  :load-path "/Users/bob/source/mentat"
  :commands mentat
  :hook ((mentat-buffer-mode . bob/mentat-enable-footer)
         (mentat-buffer-mode . bob/mentat-enable-gpu-cards))
  :custom
  (mentat-agents-auto-show nil)
  (mentat-show-injected-reminders nil)
  (mentat-tool-default-display-state 'summary)
  (mentat-streaming-tool-display-state 'live-tail)
  (mentat-voice-transcript 'minimal)
  (mentat-voice-name 'cove)
  (mentat-pi-directory (expand-file-name "~/.pi/agent"))
  (mentat-enabled-extensions
   '(codex worktree-skills claude-bridge))
  (mentat-pi-disabled-tools nil)
  (mentat-emacs-tool-instructions
   (concat
    "Prefer functional Emacs Lisp. Keep transformations explicit and limit "
    "mutation to stateful boundaries. Use Dash for list processing, s.el for "
    "strings, f.el for files and paths, and ht.el for hash tables when they "
    "make the code clearer. Use aio or request for asynchronous work or HTTP "
    "when appropriate. Prefer an existing helper over reimplementing it. "
    "Inspect package documentation before use and declare dependencies with "
    "`require`."))
  (mentat-default-provider "azure")
  (mentat-default-model "gpt-6.2-sol")
  (mentat-default-effort "medium")
  (mentat-org-skill-global-directory
   (expand-file-name "modules/mentat/skills/" user-emacs-directory))
  (mentat-prompt-template-directory
   (expand-file-name "modules/mentat/prompts/" user-emacs-directory))
  (mentat-supervisor-instructions
   (concat
    "Do not use subagents unless the user explicitly tells you to.\n"
    "Keep reasoning, investigation, implementation, and validation in the "
    "parent session.\n"
    "When explicitly requested, delegate only small, bounded tasks, such as "
    "watching CI. For CI watching, use ci-watcher with background=true.\n"
    "A matching role, potential parallelism, or specialist expertise does "
    "not authorize delegation.\n\n"
    "Keep framing, design decisions, reconciliation, and the final answer in "
    "the parent session. Keep shared-worktree edits sequential. When "
    "delegating, give the child a self-contained objective, relevant files, "
    "constraints, expected deliverable, and validation requirements. Verify "
    "the handoff against concrete evidence."))

  (mentat-pi-profiles
   `(("Work"
      :directory "~/.pi/agent"
      :environment ,bob/mentat-work-environment
      :extensions (codex worktree-skills claude-bridge)
      :arguments ("--extension" "builtin:codemode")
      :enabled-models ("azure/gpt-6.2-sol"
                       "azure/gpt-6-astra"
                       "openai-codex/gpt-6.1-terra"
                       "openai-codex/gpt-6.2-sol"
                       "openai-codex/gpt-6-astra"
                       "claude-bridge/claude-opus-5-5")
      :subagent-enabled-models ("azure/gpt-6.2-sol"
                                "azure/gpt-6-astra"
                                "azure/gpt-6-luna"
                                "openai-codex/gpt-6.2-sol"
                                "openai-codex/gpt-6-astra"
                                "openai-codex/gpt-6-luna"
                                "claude-bridge/claude-opus-5-5")
      :subagents (explorer pr-reviewer reviewer worker ci-watcher ui-manual-qa)
      :tools ,bob/mentat-profile-tools
      :disabled-tools ("grep" "find" "ls")
      :deferred-tools ,bob/mentat-deferred-tools)
     ("Gist Orchestrator"
      :directory "~/.pi/agent-gist-orchestrator"
      :environment (("MENTAT_LEDGER_RETRIEVAL" . "on-demand")
                    ("AZURE_OPENAI_BASE_URL" . "https://credits-eu-resource.services.ai.azure.com/openai/v1")
                    ("AZURE_OPENAI_API_KEY" . ,#'bob/mentat--azure-eu-api-key))
      :extensions (codex worktree-skills claude-bridge)
      :arguments ("--extension" "builtin:codemode"
                  "--append-system-prompt"
                  "/Users/bob/dotfiles/bradwell/gist-orchestrator.md")
      :subagents nil
      :tools ,(seq-difference bob/mentat-profile-tools
                              '("subagent" "subagent_progress"))
      :disabled-tools ("grep" "find" "ls"))
     ("Feature Orchestrator"
      :directory "~/.pi/agent-feature-orchestrator"
      :environment (("MENTAT_LEDGER_RETRIEVAL" . "on-demand")
                    ("AZURE_OPENAI_BASE_URL" . "https://credits-eu-resource.services.ai.azure.com/openai/v1")
                    ("AZURE_OPENAI_API_KEY" . ,#'bob/mentat--azure-eu-api-key))
      :extensions (codex worktree-skills claude-bridge)
      :arguments ("--extension" "builtin:codemode"
                  "--append-system-prompt"
                  ,(expand-file-name "modules/mentat/feature-orchestrator.md"
                                     user-emacs-directory))
      :subagents nil
      :tools ,(seq-difference bob/mentat-profile-tools
                              '("subagent" "subagent_progress"))
      :disabled-tools ("grep" "find" "ls"))
     ("Private"
      :directory "~/.pi/agent-private"
      :environment (("CLAUDE_CONFIG_DIR" . "/Users/bob/.claude-private")
                    ("MENTAT_LEDGER_RETRIEVAL" . "automatic"))
      :extensions (codex worktree-skills claude-bridge)
      :arguments ("--extension" "builtin:codemode")
      :default-provider "openai-codex"
      :default-model "gpt-6.2-sol"
      :enabled-models ("openai-codex/gpt-6.1-terra"
                       "openai-codex/gpt-6.2-sol"
                       "openai-codex/gpt-6-astra"
                       "claude-bridge/claude-opus-5-5")
      :subagent-enabled-models ("openai-codex/gpt-6.2-sol"
                                "openai-codex/gpt-6-luna"
                                "claude-bridge/claude-opus-5-5")
      :subagents (explorer pr-reviewer reviewer worker ci-watcher ui-manual-qa)
      :tools ("emacs_read"
              "emacs_read_buffer"
              "emacs_edit"
              "emacs_write"
              "emacs_grep"
              "emacs_find"
              "emacs_ls"
              "emacs_run_process"
              "emacs_eval_elisp"
              "emacs_eval_async"
              "emacs_elisp_call"
              "hindsight_recall"
              "hindsight_remember"
              "hindsight_reflect"
              "subagent"
              "subagent_progress"
              "ledger_recall"
              "ledger_search"
              "ledger_retrieve"
              "session_list"
              "session_search"
              "session_read"
              "session_search_history"
              "session_create"
              "session_message"
              "session_reload"
              "session_change_directory"
              "session_close"
              "session_kill"
              "codemode"
              "voice_stop")
      :disabled-tools ("grep" "find" "ls")
      :deferred-tools ,bob/mentat-deferred-tools)
     ("work-lisp-kernel"
      :directory "~/.pi/agent-work-lisp-kernel"
      ;; Work's environment, but automatic retrieval until the kernel can
      ;; retrieve on demand: its closed tool list has no ledger tools.
      :environment (,@bob/mentat-work-environment
                    ("MENTAT_LEDGER_RETRIEVAL" . "automatic"))
      :agent-features (voice pi-update references quick-prompts)
      :extensions (codex worktree-skills claude-bridge lisp-kernel)
      :default-provider "azure"
      :default-model "gpt-6.2-sol"
      :enabled-models ("azure/gpt-6.2-sol"
                       "azure/gpt-6-astra"
                       "openai-codex/gpt-6.1-terra"
                       "openai-codex/gpt-6.2-sol"
                       "openai-codex/gpt-6-astra"
                       "claude-bridge/claude-opus-5-5")
      :tools ("read" "edit" "write" "bash" "lisp"))
     ("private-lisp-kernel"
      :directory "~/.pi/agent-lisp-kernel"
      :environment (("CLAUDE_CONFIG_DIR" . "/Users/bob/.claude-private")
                    ("MENTAT_LEDGER_RETRIEVAL" . "automatic"))
      :agent-features (voice pi-update references quick-prompts)
      :extensions (codex worktree-skills claude-bridge lisp-kernel)
      :default-provider "openai-codex"
      :default-model "gpt-6.2-sol"
      :enabled-models ("openai-codex/gpt-6.1-terra"
                       "openai-codex/gpt-6.2-sol"
                       "openai-codex/gpt-6-astra"
                       "claude-bridge/claude-opus-5-5")
      :tools ("read" "edit" "write" "bash" "lisp"))))

  (mentat-enabled-models
   '("azure/gpt-6.2-sol"
     "azure/gpt-6-astra"
     "openai-codex/gpt-6.1-terra"
     "openai-codex/gpt-6.2-sol"
     "openai-codex/gpt-6-astra"
     "claude-bridge/claude-opus-5-5"))

  (mentat-subagent-enabled-models
   '("azure/gpt-6.2-sol"
     "azure/gpt-6-astra"
     "azure/gpt-6-luna"
     "openai-codex/gpt-6.2-sol"
     "openai-codex/gpt-6-astra"
     "openai-codex/gpt-6-luna"
     "claude-bridge/claude-opus-5-5"))

  (mentat-extension-menu-commands
   '(("C" "Codex controls" bob/mentat-codex-menu)))

  (mentat-mode-line-extra-functions nil)

  (mentat-prompt-extra-completion-at-point-functions nil)
  (mentat-prompt-word-completion-min-prefix 2)

  (mentat-prompt-extra-word-candidate-functions
   '(bob/mentat-prose-word-candidates))

  (mentat-prompt-word-correction-functions
   '(bob/mentat-word-corrections))

  (mentat-prompt-word-candidate-score-function
   #'bob/mentat-prose-word-candidate-score)

  :config
  (require 'mentat-footer)
  (require 'worktree-session
           (expand-file-name "modules/mentat/mentat-tools/worktree-session"
                             user-emacs-directory))
  ;; Mentat previews its top-ranked word inline; M-TAB shows alternatives.
  (add-hook 'mentat-prompt-mode-hook #'bob/mentat-prompt-disable-corfu-auto)
  (add-hook 'mentat-prompt-mode-hook
            (lambda ()
              (setq-local completion-preview-minimum-symbol-length 2)))
  (add-hook 'after-make-frame-functions #'bob/mentat-enable-gpu-frame)
  (mapc #'bob/mentat-enable-gpu-frame (frame-list))
  (mentat-reset-extensions)
  ;; Registered only for child sessions.  Main Mentat sessions load this
  ;; internally, so it must not be included in `mentat-enabled-extensions'.
  (mentat-define-extension mentat-emacs
    :source "/Users/bob/source/mentat/pi-extensions/src/mentat-emacs.ts"
    :tools (emacs_read emacs_read_buffer emacs_edit emacs_write
            emacs_grep emacs_find emacs_ls emacs_run_process
            emacs_eval_elisp emacs_eval_async emacs_elisp_call))
  ;; Opt basic into notices only; ordinary profiles already load this internally.
  (mentat-define-extension pi-update
    :source mentat--pi-update-file)
  (mentat-inbox-mode 1)
  (mentat-define-extension codex
    :source "/Users/bob/.pi/agent/extensions/src/codex/controls.ts")
  (mentat-define-extension worktree-skills
    :source "/Users/bob/.pi/agent/extensions/src/worktree-skills.ts")
  (with-eval-after-load 'mentat-buffer
    (autoload 'bob/gpu-snapshot "bob-gpu-snapshot" nil t)
    (autoload 'bob/gpu-record "bob-gpu-snapshot" nil t)
    (keymap-set mentat-buffer-mode-map "C" #'bob/mentat-capture-menu)
    (keymap-set mentat-buffer-mode-map "V" #'bob/gpu-record))
  (mentat-define-extension claude-bridge
    :source "npm:pi-claude-bridge@0.9.3")
  (mentat-define-extension web-search
    :source "/Users/bob/.pi/agent/extensions/src/web-search/index.ts"
    :tools (exa_search jina_reader))
  ;; Loaded from the worktree so Work keeps running the main checkout.
  (mentat-define-extension lisp-kernel
    :source "/Users/bob/source/mentat/pi-extensions/src/mentat-lisp-kernel.ts"
    :tools (lisp))

  (mentat-reset-subagent-definitions)

  (bob/mentat-define-subagent explorer
      (bob/mentat-load-agent-and-common-instructions "explorer")
    :description "Read-only project investigation"
    :model ("azure/gpt-6.2-sol" "openai-codex/gpt-6.2-sol")
    :thinking high
    :extensions (mentat-emacs)
    :concurrency 4)

  (bob/mentat-define-subagent reviewer
      (bob/mentat-load-agent-and-common-instructions "reviewer")
    :description "Review one code change and optionally run read-only validation"
    :model ("claude-bridge/claude-opus-5-5"
            "azure/gpt-6-astra" "openai-codex/gpt-6-astra")
    :thinking high
    :extensions (mentat-emacs claude-bridge)
    :concurrency 8)

  (bob/mentat-define-subagent pr-reviewer
      (bob/mentat-load-agent-and-common-instructions "pr-reviewer")
    :description "Review one assigned PR slice using the parallel-review finding format"
    :model ("claude-bridge/claude-opus-5-5"
            "azure/gpt-6-astra" "openai-codex/gpt-6-astra")
    :thinking high
    :extensions (mentat-emacs claude-bridge)
    :concurrency 8)

  (bob/mentat-define-subagent ci-watcher
      (bob/mentat-load-agent-and-common-instructions "ci-watcher")
    :description "Run and monitor project validation without changing files"
    :model ("azure/gpt-6-luna" "openai-codex/gpt-6-luna")
    :thinking high
    :extensions (mentat-emacs))

  (bob/mentat-define-subagent worker
      (bob/mentat-load-agent-and-common-instructions "worker")
    :description "Implement one bounded, well-understood delegated change"
    :model ("azure/gpt-6.2-sol" "openai-codex/gpt-6.2-sol")
    :thinking high
    :extensions (mentat-emacs))

  (bob/mentat-define-subagent effect-ts-backend-expert
      (bob/mentat-load-agent-and-common-instructions
       "effect-ts-backend-expert")
    :description "Handle one bounded Effect TypeScript task requiring specialist expertise"
    :model ("azure/gpt-6.2-sol" "openai-codex/gpt-6.2-sol")
    :thinking high
    :extensions (mentat-emacs)
    :concurrency 1
    :max-turns 50)

  (bob/mentat-define-subagent frontend-react-expert
      (bob/mentat-load-agent-and-common-instructions
       "frontend-react-expert")
    :description "Handle one bounded React frontend task requiring specialist expertise"
    :model ("azure/gpt-6.2-sol" "openai-codex/gpt-6.2-sol")
    :thinking high
    :extensions (mentat-emacs)
    :concurrency 1
    :max-turns 50)

  (bob/mentat-define-subagent ui-manual-qa
      (bob/mentat-load-agent-and-common-instructions "ui-manual-qa")
    :description "Test UI features in a web browser"
    :model ("claude-bridge/claude-opus-5-5"
            "azure/gpt-6.2-sol" "openai-codex/gpt-6.2-sol")
    :thinking medium
    :extensions (mentat-emacs claude-bridge))

  (remove-hook 'doom-modeline-mode-hook #'mentat-refresh-mode-lines)
  (add-hook 'doom-modeline-mode-hook #'mentat-refresh-mode-lines t))

(provide 'bob-mentat)

;;; bob-mentat.el ends here
