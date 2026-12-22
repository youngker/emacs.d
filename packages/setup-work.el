;;; setup-work.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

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

      (setq jira-start-date-field "customfield_10015"
            jira-end-date-field   "customfield_10639")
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

(use-package mark
  :ensure nil
  :load-path "~/.emacs.d/elisp"
  :commands
  (mark-publish mark-export-page mark-export-recursive)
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


(provide 'setup-work)
;;; setup-work.el ends here
