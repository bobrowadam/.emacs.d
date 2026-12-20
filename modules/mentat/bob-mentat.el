;;; bob-mentat.el --- Mentat configuration -*- lexical-binding: t; -*-

;;; Commentary:
;; Configuration and small integrations for Mentat, the Emacs interface to Pi.

;;; Code:

(require 'ansi-color)
(require 'seq)
(require 'subr-x)
(require 'transient)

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

(declare-function bob/elpaca-package-dir "init-generated" (package))
(declare-function fnm-auto-use-mode "fnm" (&optional arg))
(declare-function mentat--register-extension "mentat-extensions" (name source tools &optional prompt-file))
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

(defconst bob/mentat-opus-guidance
  "For a single question, answer in a few sentences. On follow-ups,
give only what's new. For routine completed work, report the result
and verification briefly. Skip process narration and recaps.
Include material caveats and blockers. Give fuller answers when asked.")

(defconst bob/mentat-kernel-profile-options
  `(:model-guidance (("claude-bridge/claude-opus-5-5" . ,bob/mentat-opus-guidance)
                     ("anthropic/claude-opus-5-5" . ,bob/mentat-opus-guidance))
    :agent-features (voice pi-update references quick-prompts)
    :extensions (codex worktree-skills claude-bridge lisp-kernel)
    :tools ("read" "edit" "write" "bash" "lisp"))
  "Runtime shared by the Work and Private profiles.")

;; Trial from 2026-12-16: let the Ledger compact Opus at 210k, matching
;; the Opus reserveTokens of 790k in ~/.pi/agent/settings.json.  Codex
;; models stay capped by the Ledger's 50%-of-window ratio.
(setenv "MENTAT_LEDGER_COMPACT_TOKENS" "210000")

(defconst bob/mentat-work-environment
  `(("CLAUDE_CONFIG_DIR" . ,(expand-file-name "~/.claude-work-2"))
    ("CODEX_HOME" . ,(expand-file-name "~/.codex-work")))
  "Environment shared by the Work profiles: Work's Claude login
(adam@gist.legal) and Codex account.")

(use-package mentat
  :demand t
  :ensure nil
  :load-path "/Users/bob/source/mentat"
  :commands mentat
  :hook ((mentat-buffer-mode . bob/mentat-enable-footer)
         (mentat-buffer-mode . bob/mentat-enable-gpu-cards))
  :custom
  (mentat-mode-line-elements '(status project session profile model warnings activity))
  (mentat-agents-auto-show nil)
  (mentat-show-routine-notices nil)
  (mentat-streaming-tool-display-state 'live-tail)
  (mentat-voice-transcript 'minimal)
  (mentat-mobile-iphone-device "00008120-001A61360C87A01E")
  (mentat-pi-directory (expand-file-name "~/.pi/agent"))
  (mentat-enabled-extensions
   '(codex worktree-skills claude-bridge))
  (mentat-emacs-tool-instructions
   (concat
    "Prefer functional Emacs Lisp. Keep transformations explicit and limit "
    "mutation to stateful boundaries. Use Dash for list processing, s.el for "
    "strings, f.el for files and paths, and ht.el for hash tables when they "
    "make the code clearer. Use aio or request for asynchronous work or HTTP "
    "when appropriate. Prefer an existing helper over reimplementing it. "
    "Inspect package documentation before use and declare dependencies with "
    "`require`."))
  (mentat-default-provider "claude-bridge")
  (mentat-default-model "claude-opus-5-5")
  (mentat-default-effort "medium")
  (mentat-fallback-model "openai-codex/gpt-6.2-sol")
  (mentat-fallback-effort nil)
  (mentat-prompt-template-directory
   (expand-file-name "modules/mentat/prompts/" user-emacs-directory))
  (mentat-supervisor-instructions
   (concat
    "Do not use subagents unless the user explicitly tells you to.\n"
    "Keep reasoning, investigation, implementation, and validation in the "
    "parent session.\n"
    "When explicitly requested, delegate only small, bounded tasks.\n"
    "For pre-merge GitHub Actions, read (doc 'github) and use github:watch-checks.\n"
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
      ,@bob/mentat-kernel-profile-options
      :default-provider "claude-bridge"
      :default-model "claude-opus-5-5"
      :default-effort "medium"
      :fallback-model "openai-codex/gpt-6.2-sol"
      :fallback-effort nil
      :quota-model-pairs (("claude-bridge/claude-opus-5-5"
                           "openai-codex/gpt-6.3-astra"))
      :enabled-models ("openai-codex/gpt-6.1-terra"
                       "openai-codex/gpt-6.2-sol"
                       "openai-codex/gpt-6.3-astra"
                       "claude-bridge/claude-opus-5-5"
                       "claude-bridge/claude-sonnet-5-5"))
     ("Private"
      :directory "~/.pi/agent-private"
      :environment (("CLAUDE_CONFIG_DIR" . "/Users/bob/.claude-private"))
      ,@bob/mentat-kernel-profile-options
      :default-provider "openai-codex"
      :default-model "gpt-6.3-astra"
      :default-effort "low"
      :fallback-model "openai-codex/gpt-6.2-sol"
      :fallback-effort nil
      :quota-model-pairs (("openai-codex/gpt-6.1-terra"
                           "claude-bridge/claude-sonnet-5-5")
                          ("claude-bridge/claude-opus-5-5"
                           "openai-codex/gpt-6.3-astra"))
      :enabled-models ("openai-codex/gpt-6.1-terra"
                       "openai-codex/gpt-6.2-sol"
                       "openai-codex/gpt-6.3-astra"
                       "claude-bridge/claude-opus-5-5"
                       "claude-bridge/claude-sonnet-5-5"))))

  (mentat-enabled-models
   '("openai-codex/gpt-6.1-terra"
     "openai-codex/gpt-6.2-sol"
     "openai-codex/gpt-6.3-astra"
     "claude-bridge/claude-opus-5-5"))

  (mentat-subagent-enabled-models
   '("openai-codex/gpt-6.2-sol"
     "openai-codex/gpt-6.3-astra"
     "openai-codex/gpt-6-luna"
     "claude-bridge/claude-opus-5-5"))

  (mentat-capture-menu-commands
   '(("a" "Audio" bob/mentat-capture-audio)))

  (mentat-extension-menu-commands
   '(("C" "Codex controls" bob/mentat-codex-menu)))

  (mentat-prompt-word-completion-min-prefix 2)

  (mentat-prompt-extra-word-candidate-functions
   '(bob/mentat-prose-word-candidates))

  (mentat-prompt-word-correction-functions
   '(bob/mentat-word-corrections))

  (mentat-prompt-word-candidate-score-function
   #'bob/mentat-prose-word-candidate-score)

  :config
  (require 'mentat-footer)
  (require 'bob-mentat-prose
           (expand-file-name "modules/mentat/mentat-tools/bob-mentat-prose"
                             user-emacs-directory))
  (advice-add 'mentat-prompt-show-completions :before-until
              #'bob/prose-correct-marked-word)
  (require 'worktree-session
           (expand-file-name "modules/mentat/mentat-tools/worktree-session"
                             user-emacs-directory))
  (require 'worktree-cleanup-scope
           (expand-file-name "modules/mentat/mentat-tools/worktree-cleanup-scope"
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
  (mentat-inbox-mode 1)
  (mentat-usage-mode 1)
  ;; Subscription usage warnings belong in the footer, not the inbox.
  (with-eval-after-load 'mentat-errors
    (add-to-list 'mentat-error-inbox-blocklist
                 '(pi-notify . "rate limit warning: ")))
  (mentat-define-extension codex
    :source "/Users/bob/.pi/agent/extensions/src/codex/controls.ts")
  (mentat-define-extension worktree-skills
    :source "/Users/bob/.pi/agent/extensions/src/worktree-skills.ts")
  (with-eval-after-load 'mentat-prompt
    (keymap-set mentat--prompt-map "C-c M-c" #'mentat--prompt-exit-with-ledger))
  (with-eval-after-load 'mentat-buffer
    (autoload 'bob/gpu-snapshot "bob-gpu-snapshot" nil t)
    (autoload 'bob/gpu-record "bob-gpu-snapshot" nil t)
    (keymap-set mentat-buffer-mode-map "C" #'bob/gpu-snapshot)
    (keymap-set mentat-buffer-mode-map "V" #'bob/gpu-record)
    (keymap-set mentat-buffer-mode-map "M-S" #'mentat-toggle-sessions-sidebar))
  (with-eval-after-load 'mentat-ui
    (transient-suffix-put 'mentat-menu 'mentat-rewrite-region :key "C-/"))
  (setopt mentat-rewrite-region-pi-arguments
          '("--provider" "openai-codex" "--model" "gpt-6.2-sol" "--thinking" "low"))
  (mentat-define-extension claude-bridge
    :source "npm:pi-claude-bridge@0.13.3")
  (mentat-define-extension gist-orchestrator
    :prompt-file (expand-file-name "modules/mentat/roles/bradwell/gist-orchestrator-role.md"
                                  user-emacs-directory))
  (mentat-define-extension gist-pr-reviewer
    :prompt-file (expand-file-name "modules/mentat/roles/bradwell/gist-pr-reviewer-role.md"
                                  user-emacs-directory))
  (mentat-define-extension on-call
    :prompt-file (expand-file-name "modules/mentat/roles/bradwell/on-call-role.md"
                                  user-emacs-directory))
  (mentat-define-extension feature-orchestrator
    :prompt-file (expand-file-name "modules/mentat/roles/feature-orchestrator-role.md"
                                  user-emacs-directory))
  (mentat-define-extension chat
    :prompt-file (expand-file-name "modules/mentat/roles/chat-role.md"
                                  user-emacs-directory))
  (mentat-define-extension mentat-orchestrator
    :prompt-file (expand-file-name "modules/mentat/roles/mentat-orchestrator-role.md"
                                  user-emacs-directory))
  ;; Loaded from the worktree so Work keeps running the main checkout.
  (mentat-define-extension lisp-kernel
    :source "/Users/bob/source/mentat/pi-extensions/src/mentat-lisp-kernel.ts"
    :tools (lisp))

  (mentat-reset-subagent-definitions)

  (remove-hook 'doom-modeline-mode-hook #'mentat-refresh-mode-lines)
  (add-hook 'doom-modeline-mode-hook #'mentat-refresh-mode-lines t))

(provide 'bob-mentat)

;;; bob-mentat.el ends here
