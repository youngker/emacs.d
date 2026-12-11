;;; setup-work.el --- -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

;;; Jira auth via auth-source

(require 'auth-source)
(require 'seq)
(require 'url-parse)

(defun my/jira-auth-entry ()
  "Get Jira credentials from auth-source."
  (let* ((host (url-host (url-generic-parse-url jiralib-url)))
         (entries (auth-source-search
                   :host host
                   :port "jira"
                   :max 1
                   :require '(:user :secret)))
         (entry (car entries)))
    (unless entry
      (user-error "Jira credentials not found: %s" host))
    entry))

(defun my/jira-url-from-authinfo ()
  "Get Jira URL from auth-source."
  (let* ((entries (auth-source-search :port "jira" :max 20))
         (entry
          (seq-find
           (lambda (e)
             (string-match-p
              "\\(atlassian\\.net\\|jira\\)"
              (or (plist-get e :host) "")))
           entries)))
    (unless entry
      (user-error "Jira authinfo entry not found"))
    (concat "https://" (plist-get entry :host))))

(defun my/jira-configure-auth ()
  "Configure jiralib Basic Authentication from auth-source."
  (let* ((entry (my/jira-auth-entry))
         (user (plist-get entry :user))
         (secret (plist-get entry :secret))
         (token (if (functionp secret)
                    (funcall secret)
                  secret)))
    (unless (and user token)
      (user-error "Jira username or API token is missing"))
    (setq jiralib-token
          (cons "Authorization"
                (concat "Basic "
                        (base64-encode-string
                         (encode-coding-string
                          (concat user ":" token) 'utf-8)
                         t)))
          jiralib-user-login-name user)
    (message "Jira authentication configured for %s" user)))

(defun my/org-jira-get-subtasks-full (parent-key)
  (interactive
   (list (read-string "Parent issue key: ")))
  (org-jira-get-issues-from-custom-jql
   (list
    (list :jql (format "parent = %s" parent-key)
          :limit 100
          :filename (format "%s-subtasks" parent-key)))))

(use-package org-jira
  :ensure t
  :init
  (setq jiralib-url (my/jira-url-from-authinfo)
        org-jira-working-dir "~/org/jira"
        org-jira-default-jql
        "assignee = currentUser() AND resolution = Unresolved ORDER BY updated DESC"

        org-jira-custom-jqls
        '((:jql "assignee = currentUser() AND resolution = Unresolved ORDER BY priority, created DESC"
           :limit 30
           :filename "my-open")
          (:jql "assignee = currentUser() AND status = 'In Review'"
           :limit 20
           :filename "my-review"))

        org-jira-progress-issue-flow
        '(("To Do" . "In Progress")
          ("In Progress" . "Done")))

  :config
  (setq org-jira-update-issue-details-include-reporter nil
        org-jira-update-issue-details-include-issuetype nil)
  ;; Set jiralib-token before any Jira API request.
  (my/jira-configure-auth)

  :bind-keymap
  ("C-c j" . org-jira-map))

(use-package mark
  :ensure nil
  :load-path "~/.emacs.d/elisp"
  :preface
  (defun mark-get-authinfo ()
    (let* ((entries (auth-source-search :port "jira" :max 20))
           (entry
            (seq-find
             (lambda (e)
               (string-match-p
                "\\(atlassian\\.net\\|jira\\)"
                (or (plist-get e :host) "")))
             entries)))
      (unless entry
        (user-error "Jira authinfo entry not found"))

      (setq mark-authinfo-host (concat "https://" (plist-get entry :host) "/wiki")
            mark-user (plist-get entry :user)
            mark-token (plist-get entry :secret))))
  :config
  (mark-get-authinfo)
  (setq mark-export-directory (expand-file-name "~/atl/test")))

(use-package jira
  :ensure nil
  :load-path "~/.emacs.d/elisp"
  :commands (jira-list jira-view jira-init)
  :preface
  (defun jira-get-authinfo ()
    (let* ((entries (auth-source-search :port "jira" :max 20))
           (entry
            (seq-find
             (lambda (e)
               (string-match-p
                "\\(atlassian\\.net\\|jira\\)"
                (or (plist-get e :host) "")))
             entries)))
      (unless entry
        (user-error "Jira authinfo entry not found"))

      (setq jira-authinfo-host (plist-get entry :host)
            jira-login (plist-get entry :user)
            jira-token (plist-get entry :secret)
            jira-project "APTEAM"
            jira-projects '("APTEAM" "UD25")
            jira-board "None"
            jira-executable (expand-file-name "~/go/bin/jira")
            jira-view-local-time nil
            jira-server (concat "https://" (plist-get entry :host)))))
  :hook
  ((jira-list-mode
    jira-view-mode
    jira-compose-mode) . (lambda ()
    (setq-local global-hl-line-mode nil)
    (setq show-trailing-whitespace nil)))
  :config
  (jira-get-authinfo))


(provide 'setup-work)
;;; setup-work.el ends here
