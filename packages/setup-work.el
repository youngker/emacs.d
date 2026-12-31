;;; setup-work.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(use-package jira
  :ensure nil
  :load-path "~/.emacs.d/elisp"
  :commands (jira-list jira-view jira-init)
  :bind ("C-c w j" . jira-menu)
  :custom
  ;; Server, login and token come from the *.atlassian.net entry in authinfo.
  (jira-executable "~/go/bin/jira")
  (jira-project "APTEAM")
  (jira-projects '("APTEAM" "UD25"))
  (jira-board "None")
  (jira-start-date-field "customfield_10015")
  (jira-end-date-field "customfield_10639")
  :hook
  ((jira-list-mode
    jira-view-mode
    jira-compose-mode) . (lambda ()
    (setq-local global-hl-line-mode nil)
    (setq show-trailing-whitespace nil))))

(use-package mark
  :ensure nil
  :load-path "~/.emacs.d/elisp"
  :commands
  (mark-publish mark-publish-dry-run mark-export-page mark-export-recursive)
  :bind ("C-c w m" . mark-menu)
  :custom
  ;; Site, user and token come from the *.atlassian.net entry in authinfo.
  (mark-export-directory "~/atl/test/"))


(provide 'setup-work)
;;; setup-work.el ends here
