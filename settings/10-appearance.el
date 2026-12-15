;;; 10-appearance.el --- -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(load custom-file)

(load-theme 'nord)

(blink-cursor-mode -1)
(global-font-lock-mode +1)
(global-hl-line-mode +1)
(tooltip-mode -1)

(provide '10-appearance)
;;; 10-appearance.el ends here
