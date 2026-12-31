;;; setup-ai.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(defun agent-shell-antigravity-bootstrap (&optional force)
  "Download and install the latest Antigravity ACP server binary."
  (interactive "P")
  (let* ((arch (pcase (car (split-string system-configuration "-"))
                 ((or "x86_64" "amd64") "x86_64")
                 ((or "aarch64" "arm64") "aarch64")
                 (a a)))
         (os (pcase system-type ('darwin "darwin") ('windows-nt "windows") (_ "linux")))
         (platform (format "%s-%s" os arch))
         (install-dir (agent-shell-cache-dir "antigravity" platform))
         (bin-name (file-name-nondirectory (car agent-shell-antigravity-acp-command)))
         (bin-path (expand-file-name bin-name install-dir)))
    (unless (and (not force) (file-executable-p bin-path))
      (message "Antigravity: bootstrapping server for %s..." platform)
      (make-directory install-dir t)
      (let* ((reg-url "https://raw.githubusercontent.com/agentclientprotocol/registry/main/antigravity-acp/agent.json")
             (reg (with-temp-buffer
                    (url-insert-file-contents reg-url)
                    (json-parse-buffer :object-type 'alist)))
             (archive-url (map-nested-elt reg `(distribution binary ,(intern platform) archive)))
             (zip (expand-file-name "server.zip" install-dir)))
        (url-copy-file archive-url zip t)
        (call-process "unzip" nil nil nil "-o" "-q" zip "-d" install-dir)
        (delete-file zip)
        (set-file-modes bin-path #o755)))
    (setq agent-shell-antigravity-acp-command
          (cons bin-path (cdr agent-shell-antigravity-acp-command)))
    (message "Antigravity: using ACP server at %s" bin-path)
    bin-path))

(use-package agent-shell
  :commands
  (agent-shell agent-shell-goose-start-agent)
  :config
  (agent-shell-toggle-logging)
  (setq agent-shell-anthropic-default-model-id "sonnet")
  (setq agent-shell-anthropic-authentication
        (agent-shell-anthropic-make-authentication
         :login t
         ;;         :api-key (lambda () (auth-source-pick-first-password :user "apikey"))
         ))
  (setq agent-shell-anthropic-claude-environment
        (agent-shell-make-environment-variables :inherit-env t)
        ;; (agent-shell-make-environment-variables
        ;;  "ANTHROPIC_BASE_URL" (concat "https://" (plist-get (car (auth-source-search :user "apikey" :max 1)) :host))
        ;;  "ANTHROPIC_MODEL" "claude-haiku-4-5"
        ;;  "CLAUDE_MODEL" "claude-haiku-4-5"
        ;;  "CLAUDE_CODE_SUBAGENT_MODEL" "claude-haiku-4-5"
        ;;  "CLAUDE_CODE_ENABLE_GATEWAY_MODEL_DISCOVERY" "1")
        )
  (setq agent-shell-antigravity-authentication
        (agent-shell-antigravity-make-authentication :login t))
  (setq agent-shell-google-authentication
        (agent-shell-google-make-authentication :login t))
  (setq agent-shell-google-gemini-command
        '("gemini" "--experimental-acp" "-m" "gemini-2.5-pro")))

(use-package eca
  :vc (:url "https://github.com/editor-code-assistant/eca-emacs" :rev :newest)
  :custom
  (eca-chat-window-side nil)
  (eca-chat-use-side-window nil)
  :bind
  (;; chat
   ("C-c a a" . eca)
   ("C-c a t" . eca-chat-toggle-window)
   ("C-c a p" . eca-chat-send-prompt)
   ("C-c a e" . eca-chat-compose)
   ("C-c a x" . eca-chat-add-context-to-user-prompt)
   ("C-c a k" . eca-chat-stop-prompt)
   ;; code at point
   ("C-c a i" . eca-chat-inline-prompt)
   ("C-c a r" . eca-rewrite)
   ("C-c a c" . eca-complete)
   ;; chats and sessions
   ("C-c a l" . eca-switch-to-chat)
   ("C-c a n" . eca-chat-go-to-next-attention)
   ("C-c a R" . eca-chat-resume)
   ("C-c a w" . eca-workspaces)
   ("C-c a j" . eca-jobs)
   ("C-c a s" . eca-settings)
   ("C-c a m" . eca-transient-menu))
  :commands
  (eca)
  :config
  (set-face-attribute 'tab-line nil :inherit 'default :height 150))

(use-package gptel
  :commands
  (gptel gptel-menu gptel-send)
  :defines
  (gptel-model
   gptel-backend)
  :functions
  (gptel-make-ollama)
  :custom
  (gptel-default-mode 'markdown-mode)
  :config
  (setq litellm-backend
        (gptel-make-openai "litellm"
          :host (plist-get (car (auth-source-search :user "apikey" :max 1)) :host)
          :protocol "https"
          :endpoint "/v1/chat/completions"
          :key 'gptel-api-key-from-auth-source
          :models '(gemini-3.8-flash claude-haiku-5-5 claude-sonnet-5-5)))

  (setq ollama-backend (gptel-make-ollama "ollama"
                         :stream t
                         :host "localhost:11434"
                         :models '(gemma4:latest)))

  (setq lmstudio-backend (gptel-make-openai "LM Studio"
                           :host "localhost:1234"
                           :protocol "http"
                           :models '("local-model")))

  (setq gptel-sources (list litellm-backend
                            ollama-backend
                            lmstudio-backend))

  ;;(setq gptel-track-response nil)
  (setq gptel-backend litellm-backend)
  (setq gptel-model "claude-sonnet-5-5"))

(use-package gptel-prompts
  :vc (gptel-prompts :url "https://github.com/jwiegley/gptel-prompts"
                     :branch "main"
                     :rev :newest)
  :after (gptel)
  :demand t
  :config
  (gptel-prompts-update)
  (gptel-prompts-add-update-watchers))

(provide 'setup-ai)
;;; setup-ai.el ends here
