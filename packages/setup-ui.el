;;; setup-ui.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(use-package ace-window
  :bind
  ("C-x o" . ace-window)
  :custom
  ;; No `j': it selects a buffer in `aw-dispatch-alist'.
  (aw-keys '(?a ?s ?d ?f ?g ?h ?k ?l)))

(use-package avy
  :functions
  (avy-setup-default)
  :bind
  ("C-c ;" . avy-goto-char)
  :config
  (avy-setup-default))

(use-package corfu
  :ensure t
  :custom
  (corfu-auto t)
  (corfu-auto-delay 0.2)
  (corfu-auto-prefix 2)
  (corfu-cycle t)
  :init
  (global-corfu-mode))

(use-package default-text-scale
  :bind
  (("C-M-=" . default-text-scale-increase)
   ("C-M--" . default-text-scale-decrease)))

(use-package diff-hl
  :defines
  (diff-hl-side)
  :functions
  (global-diff-hl-mode
   diff-hl-margin-mode)
  :init
  (global-diff-hl-mode)
  :config
  (setq diff-hl-side 'left)
  (diff-hl-margin-mode))

(use-package diminish
  :commands diminish)

(use-package dired
  :ensure nil
  :hook
  (dired-mode . dired-hide-details-mode))

(use-package dired-git-info
  :bind (:map dired-mode-map
         (")" . dired-git-info-mode)))

(use-package eldoc
  :ensure nil
  :diminish
  :hook
  (prog-mode . eldoc-mode))

(use-package elec-pair
  :ensure nil
  :hook
  (prog-mode . electric-pair-mode)
  (paredit-mode . (lambda () (electric-pair-mode 0)))
  :custom
  (electric-pair-inhibit-predicate
   (lambda (c) (minibufferp))))

(use-package expand-region
  :bind
  ("C-c =" . er/expand-region))

(use-package google-translate
  :defines
  (google-translate-translation-directions-alist
   google-translate-backend-method)
  :bind
  ("C-c t" . google-translate-smooth-translate)
  :preface
  (defun google-translate--search-tkk ()
    "Search TKK."
    (list 430675 2721866130))
  :init
  ;; (setq google-translate-output-destination 'popup)
  (setq google-translate-backend-method 'curl
        google-translate-translation-directions-alist
        '(("en" . "ko") ("ko" . "en"))))

(use-package highlight-symbol
  :diminish
  :defines
  (highlight-symbol-colors
   highlight-symbol-foreground-color)
  :bind
  ("C-c ." . highlight-symbol)
  :hook
  ((prog-mode html-mode css-mode) . highlight-symbol-mode)
  ((prog-mode html-mode css-mode) . highlight-symbol-nav-mode)
  :config
  (setq highlight-symbol-colors
        '("#BF616A" "#D08770" "#EBCB8B" "#A3BE8C" "#B48EAD"
          "#5E81AC" "#81A1C1" "#88C0D0" "#8FBCBB"))
  (setq highlight-symbol-foreground-color "#D8DEE9"))

(use-package multiple-cursors
  :bind
  (("C-S-c C-S-c" . mc/edit-lines)
   ("C->"         . mc/mark-next-like-this)
   ("C-<"         . mc/mark-previous-like-this)
   ("C-c C-<"     . mc/mark-all-like-this)))

(use-package page-break-lines
  :diminish
  :functions
  (global-page-break-lines-mode
   page-break-lines-mode)
  :init
  (global-page-break-lines-mode)
  :config
  (page-break-lines-mode))

(use-package rainbow-mode
  :diminish
  :preface
  (defun enable-rainbow-mode ()
    (when (string-match "\\(color-theme-\\|-theme\\|init\\.el\\)" (buffer-name))
      (rainbow-mode)))
  :hook
  (emacs-lisp-mode . enable-rainbow-mode)
  ((css-mode html-mode sass-mode) . rainbow-mode))

(use-package shackle
  :defines
  (shackle-rules
   shackle-default-rule
   shackle-default-size
   shackle-inhibit-window-quit-on-same-windows)
  :functions
  (shackle-mode)
  :init
  (shackle-mode)
  :config
  (setq shackle-rules
        '(("*Help*" :align t :select t)
          ("*Google Translate*" :align t :select t)
          ("*Embark Export*" :align t :select t)
          (" *undo-tree*" :align right :size 0.1)
          ((grep-mode compilation-mode) :align t :select t)
          ("*xref*" :popup t :regexp t :align t :select t)
          ("*Cargo .*" :popup t :regexp t :align t :select t)
          ("*Flymake diagnostics .*" :popup t :regexp t :align t :select t)
          ("\\`\\*cider-repl .*" :regexp t :align t :size 0.2)
          ((inferior-scheme-mode "*shell*" "*eshell*") :popup t :align t))
        shackle-default-rule '(:select t)
        shackle-default-size 0.4
        shackle-inhibit-window-quit-on-same-windows t))

(use-package undo-tree
  :bind
  ("C-x u" . undo-tree-visualize)
  :diminish
  :commands global-undo-tree-mode
  :config
  (global-undo-tree-mode))

(use-package uniquify
  :ensure nil
  :defer t
  :init
  (setq uniquify-buffer-name-style 'reverse
        uniquify-separator " • "
        uniquify-after-kill-buffer-p t
        uniquify-ignore-buffers-re "^\\*"))

(use-package visual-regexp
  :bind
  ("M-/" . vr/replace))

(use-package volatile-highlights
  :diminish
  :functions
  (volatile-highlights-mode)
  :init
  (volatile-highlights-mode))

(use-package which-key
  :diminish
  :commands which-key-mode
  :functions
  (which-key-setup-side-window-right)
  :config
  (which-key-mode)
  (which-key-setup-side-window-right))

(use-package whitespace-cleanup-mode
  :defines
  (whitespace-cleanup-mode-initially-clean)
  :functions
  (global-whitespace-cleanup-mode)
  :init
  (global-whitespace-cleanup-mode)
  :config
  ;; Show the lighter only in buffers that need a cleanup.
  (setf (alist-get 'whitespace-cleanup-mode minor-mode-alist)
        '((:eval (unless whitespace-cleanup-mode-initially-clean " WSC!")))))

(use-package windmove
  :ensure nil
  ;; Global bindings rather than `windmove-default-keybindings', whose
  ;; minor mode would shadow the S-<arrow> keys of Org.
  :bind
  (("S-<left>"  . windmove-left)
   ("S-<right>" . windmove-right)
   ("S-<up>"    . windmove-up)
   ("S-<down>"  . windmove-down)))

(use-package winner
  :ensure nil
  :functions
  (winner-mode)
  :init
  (winner-mode))

(use-package xclip
  :functions
  (xclip-mode)
  :if (and
       (not (display-graphic-p))
       (or
        (string-equal system-type "darwin")
        (and (string-equal system-type "gnu/linux")
             (executable-find "xclip"))))
  :config
  (xclip-mode +1))

(use-package ztree
  :commands ztree-diff
  :defines
  (ztree-draw-unicode-lines
   ztreediff-mode-map)
  :config
  (set-face-attribute
   'ztreep-diff-model-add-face  nil :foreground "#87cefa")
  (setq ztree-draw-unicode-lines t)
  (bind-keys :map ztreediff-mode-map
    ("p" . previous-line)
    ("n" . next-line)))

(provide 'setup-ui)
;;; setup-ui.el ends here
