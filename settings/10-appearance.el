;;; 10-appearance.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(setq custom-file (expand-file-name "custom.el" minimal-emacs-user-directory))
(load custom-file)

(setq xterm-extra-capabilities '(reportBackground))

(add-to-list 'custom-theme-load-path
             (expand-file-name "elisp/themes" minimal-emacs-user-directory))
(load-theme 'nord)

(blink-cursor-mode -1)
(global-font-lock-mode +1)
(global-hl-line-mode +1)
(tooltip-mode -1)

(defun my/setup-fonts ()
  (when (display-graphic-p)
    (set-fontset-font t 'hangul (font-spec :family "Noto Sans CJK KR"))
    (setq face-font-rescale-alist '(("Noto Sans CJK KR" . 0.9)))))

(add-hook 'server-after-make-frame-hook #'my/setup-fonts)
(unless (daemonp) (my/setup-fonts))

(provide '10-appearance)
;;; 10-appearance.el ends here
