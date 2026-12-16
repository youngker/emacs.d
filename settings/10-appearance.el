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

(defun my/setup-fonts ()
  (when (display-graphic-p)
    (set-fontset-font t 'hangul (font-spec :family "Noto Sans CJK KR"))
    (setq face-font-rescale-alist '(("Noto Sans CJK KR" . 0.9)))))

(add-hook 'server-after-make-frame-hook #'my/setup-fonts)
(unless (daemonp) (my/setup-fonts))

(provide '10-appearance)
;;; 10-appearance.el ends here
