;;; 10-appearance.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(setq custom-file (expand-file-name "custom.el" minimal-emacs-user-directory))
(load custom-file)

(setq xterm-extra-capabilities nil)
(setq frame-background-mode 'dark)

(require 'cl-lib)

(defun my/nord-set-faces ()
  "Override faces of the `nord' theme."
  (let ((class '((class color) (min-colors 89)))
        (nord00 "#2E3440")
        (nord01 "#3B4252")
        (nord02 "#434C5E")
        (nord03 "#4C566A")
        (nord04 "#D8DEE9")
        (nord05 "#E5E9F0")
        (nord06 "#ECEFF4")
        (nord07 "#8FBCBB")
        (nord08 "#88C0D0")
        (nord09 "#81A1C1")
        (nord10 "#5E81AC")
        (nord11 "#BF616A")
        (nord12 "#D08770")
        (nord13 "#EBCB8B")
        (nord14 "#A3BE8C")
        (nord15 "#B48EAD"))
    (custom-theme-set-faces
     'nord
     ;; base
     `(default ((((type tty))
                 (:foreground ,nord04 :background "unspecified-bg"))
                (t
                 (:foreground ,nord04 :background ,nord00))))
     `(trailing-whitespace ((,class (:background ,nord11))))
     `(minibuffer-nonselected ((,class (:foreground ,nord12 :weight normal))))
     ;; ace-window
     `(aw-leading-char-face ((,class (:foreground ,nord11))))
     ;; consult
     `(consult-grep-context ((,class (:background ,nord11 :foreground ,nord13))))
     `(consult-highlight-match ((,class (:background ,nord11 :foreground ,nord04))))
     `(consult-line-number ((,class (:foreground ,nord13))))
     `(consult-preview-cursor ((,class (:background ,nord13 :foreground ,nord02))))
     `(consult-preview-insertion ((,class (:background ,nord02))))
     `(consult-preview-match ((,class (:background ,nord11 :foreground ,nord04))))
     ;; corfu
     `(corfu-default ((,class (:foreground ,nord04 :background ,nord02))))
     `(corfu-current ((,class (:background ,nord03 :weight normal))))
     `(corfu-bar ((,class (:background ,nord03))))
     `(corfu-border ((,class (:background ,nord01))))
     `(corfu-annotations ((,class (:foreground ,nord12))))
     ;; eca
     `(eca-chat-usage-string-face ((,class (:foreground ,nord08 :height 0.9))))
     `(eca-chat-elapsed-time-face ((,class (:foreground ,nord08 :height 0.9))))
     ;; ediff
     `(ediff-current-diff-A ((,class (:foreground ,nord06 :background ,nord11))))
     `(ediff-current-diff-Ancestor ((,class (:foreground ,nord06 :background ,nord11))))
     `(ediff-current-diff-B ((,class (:foreground ,nord06 :background ,nord12))))
     `(ediff-current-diff-C ((,class (:foreground ,nord06 :background ,nord10))))
     `(ediff-even-diff-A ((,class (:background ,nord01))))
     `(ediff-even-diff-Ancestor ((,class (:background ,nord01))))
     `(ediff-even-diff-B ((,class (:background ,nord01))))
     `(ediff-even-diff-C ((,class (:background ,nord01))))
     `(ediff-fine-diff-A ((,class (:foreground ,nord06 :background ,nord14 :weight normal))))
     `(ediff-fine-diff-Ancestor ((,class (:foreground ,nord06 :background ,nord14 :weight normal))))
     `(ediff-fine-diff-B ((,class (:foreground ,nord06 :background ,nord15 :weight normal))))
     `(ediff-fine-diff-C ((,class (:foreground ,nord06 :background ,nord13 :weight normal))))
     `(ediff-odd-diff-A ((,class (:background ,nord02))))
     `(ediff-odd-diff-Ancestor ((,class (:background ,nord02))))
     `(ediff-odd-diff-B ((,class (:background ,nord02))))
     `(ediff-odd-diff-C ((,class (:background ,nord02))))
     ;; eshell
     `(eshell-ls-archive ((,class (:bold t :foreground ,nord12))))
     `(eshell-ls-backup ((,class (:foreground ,nord03))))
     `(eshell-ls-clutter ((,class (:foreground ,nord04))))
     `(eshell-ls-directory ((,class (:bold t :foreground ,nord11))))
     `(eshell-ls-executable ((,class (:foreground ,nord14))))
     `(eshell-ls-missing ((,class (:foreground ,nord07))))
     `(eshell-ls-product ((,class (:foreground ,nord13))))
     `(eshell-ls-readonly ((,class (:foreground ,nord03))))
     `(eshell-ls-special ((,class (:foreground ,nord13))))
     `(eshell-ls-symlink ((,class (:underline t :foreground ,nord08))))
     `(eshell-ls-unreadable ((,class (:foreground ,nord15))))
     ;; ghostel
     `(ghostel ((,class (:foreground ,nord04 :background ,nord00))))
     `(ghostel-color-black ((,class (:foreground ,nord01 :background ,nord01))))
     `(ghostel-color-blue ((,class (:foreground ,nord10 :background ,nord10))))
     `(ghostel-color-cyan ((,class (:foreground ,nord07 :background ,nord07))))
     `(ghostel-color-green ((,class (:foreground ,nord14 :background ,nord14))))
     `(ghostel-color-magenta ((,class (:foreground ,nord15 :background ,nord15))))
     `(ghostel-color-red ((,class (:foreground ,nord11 :background ,nord11))))
     `(ghostel-color-white ((,class (:foreground ,nord05 :background ,nord05))))
     `(ghostel-color-yellow ((,class (:foreground ,nord13 :background ,nord13))))
     `(ghostel-color-bright-black ((,class (:foreground ,nord03 :background ,nord03))))
     `(ghostel-color-bright-blue ((,class (:foreground ,nord09 :background ,nord09))))
     `(ghostel-color-bright-cyan ((,class (:foreground ,nord08 :background ,nord08))))
     `(ghostel-color-bright-red ((,class (:foreground ,nord12 :background ,nord12))))
     `(ghostel-color-bright-white ((,class (:foreground ,nord06 :background ,nord06))))
     ;; helm
     `(helm-candidate-number ((,class (:foreground ,nord13 :weight bold))))
     `(helm-codesearch-file-face ((,class (:foreground ,nord14 :slant italic))))
     `(helm-codesearch-lineno-face ((,class (:foreground ,nord13))))
     `(helm-codesearch-source-face ((,class (:foreground ,nord03))))
     `(helm-ff-dotted-directory ((,class (:foreground ,nord09))))
     `(helm-ff-dotted-symlink-directory ((,class (:foreground ,nord07 :weight normal))))
     `(helm-ff-file-extension ((,class (:foreground ,nord13))))
     ;; highlight-symbol
     `(highlight-symbol-face ((,class (:foreground ,nord13 :background ,nord01))))
     ;; magit
     `(magit-diff-added ((,class (:foreground ,nord14))))
     `(magit-diff-added-highlight ((,class (:foreground ,nord14 :background ,nord02))))
     `(magit-diff-removed ((,class (:foreground ,nord11))))
     `(magit-diff-removed-highlight ((,class (:foreground ,nord11 :background ,nord02))))
     ;; orderless
     `(orderless-match-face-0 ((,class (:foreground ,nord11))))
     `(orderless-match-face-1 ((,class (:foreground ,nord12))))
     `(orderless-match-face-2 ((,class (:foreground ,nord13))))
     `(orderless-match-face-3 ((,class (:foreground ,nord14))))
     ;; org
     `(org-level-1 ((,class (:foreground ,nord08 :weight extra-bold))))
     `(org-level-3 ((,class (:foreground ,nord08 :weight semi-bold))))
     `(org-level-4 ((,class (:foreground ,nord08 :weight normal))))
     ;; term
     `(term-color-blue ((,class (:foreground ,nord10 :background ,nord10))))
     `(term-color-bright-black ((,class (:foreground ,nord03 :background ,nord03))))
     `(term-color-bright-blue ((,class (:foreground ,nord09 :background ,nord09))))
     `(term-color-bright-cyan ((,class (:foreground ,nord08 :background ,nord08))))
     `(term-color-bright-red ((,class (:foreground ,nord12 :background ,nord12))))
     `(term-color-bright-white ((,class (:foreground ,nord06 :background ,nord06))))
     ;; xref
     `(xref-file-header ((,class (:foreground ,nord14))))
     `(xref-line-number ((,class (:foreground ,nord09))))
     `(xref-match ((,class (:foreground ,nord13)))))))

(use-package nord-theme
  :no-require t
  :config
  (cl-letf (((symbol-function 'display-graphic-p) #'always))
    (load-theme 'nord t t))
  (enable-theme 'nord)
  (my/nord-set-faces)
  (enable-theme 'nord))

(blink-cursor-mode -1)
(global-font-lock-mode +1)
(global-hl-line-mode +1)
(tooltip-mode -1)

(defun my/setup-fonts ()
  (when (display-graphic-p)
    (set-fontset-font t 'hangul (font-spec :family "D2Coding-14"))))

(add-hook 'server-after-make-frame-hook #'my/setup-fonts)
(unless (daemonp) (my/setup-fonts))

(defun my/hide-tty-menu-bar (&optional _frame)
  "Hide the menu bar in every terminal frame."
  (dolist (frame (frame-list))
    (unless (display-graphic-p frame)
      (set-frame-parameter frame 'menu-bar-lines 0))))

(when (eq system-type 'darwin)
  (add-hook 'after-make-frame-functions #'my/hide-tty-menu-bar))

(provide '10-appearance)
;;; 10-appearance.el ends here
