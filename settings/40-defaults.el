;;; 40-defaults.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(setq-default
 auto-revert-verbose nil
 column-number-mode t
 delete-selection-mode t
 electric-indent-mode nil
 font-use-system-font t
 next-error-highlight t
 next-error-highlight-no-select t
 recenter-redisplay nil
 scroll-margin 0
 shift-select-mode nil
 show-trailing-whitespace t
 visible-cursor nil)

(global-auto-revert-mode +1)
(savehist-mode +1)
(winner-mode +1)
(xterm-mouse-mode +1)
(unless window-system
  (global-set-key (kbd "<mouse-4>") 'mwheel-scroll)
  (global-set-key (kbd "<mouse-5>") 'mwheel-scroll))
(when (featurep 'ns)
  (global-set-key (kbd "<mouse-4>") (kbd "<wheel-up>"))
  (global-set-key (kbd "<mouse-5>") (kbd "<wheel-down>")))

;; locale
(add-hook 'set-language-environment-hook #'use-default-char-width-table)
(set-language-environment "Korean")
(set-char-table-range char-width-table '(#x2690 . #x2692) 1)
(set-default-coding-systems 'utf-8)
(setq locale-coding-system 'utf-8)
(set-terminal-coding-system 'utf-8)
(set-keyboard-coding-system 'utf-8)
(prefer-coding-system 'utf-8)

(when (equal system-type 'darwin)
  (setq mac-option-modifier 'meta)
  (setq mac-command-modifier 'super)
  (setq ns-function-modifier 'hyper))

(provide '40-defaults)
;;; 40-defaults.el ends here
