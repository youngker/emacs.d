;;; setup-dev.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(use-package aggressive-indent
  :commands aggressive-indent-mode
  :diminish
  :hook ((lisp-mode emacs-lisp-mode clojure-mode scheme-mode) . aggressive-indent-mode)
  :config
  (aggressive-indent-mode t))

(use-package c-ts-mode
  :ensure nil
  :preface
  (defun c-ts-mode-common-setup-hook ()
    (setq-local c-ts-mode-indent-style "linux"
                c-ts-mode-indent-offset 4
                indent-tabs-mode nil))
  :bind
  (:map c-ts-mode-map
   ("C-c ." . nil)
   :map c++-ts-mode-map
   ("C-c ." . nil))
  :hook
  ((c-ts-mode c++-ts-mode) . c-ts-mode-common-setup-hook))

(use-package cargo
  :diminish cargo-minor-mode
  :defines
  (cargo-minor-mode)
  :bind
  (:map cargo-minor-mode
   (("M-1" . cargo-process-build)
    ("M-2" . cargo-process-run)))
  :hook
  (rust-mode . cargo-minor-mode))

(use-package clang-format
  :commands clang-format-buffer
  :bind
  ("C-c c r" . clang-format-buffer))

(use-package clojure-mode
  :mode ("\\.clj\\'" "\\.cljs\\'" "\\.cljc\\'")
  :defines
  (inferior-lisp-program)
  :config
  (setq inferior-lisp-program "lein repl"))

(use-package cmake-mode
  :mode (("CMake[^/\\]*\\.txt\\'" . cmake-mode)
         ("\\.cmake\\'" . cmake-mode)))

(use-package cmake-project
  :diminish
  :functions
  (cmake-project-mode)
  :preface
  (defun maybe-cmake-project-hook ()
    (if (file-exists-p "CMakeLists.txt")
        (cmake-project-mode)))
  :hook
  ((c-mode c++-mode) . maybe-cmake-project-hook))

(use-package eglot
  :ensure nil
  :hook
  ((c-mode
    c-ts-mode
    c++-mode
    c++-ts-mode
    clojure-mode
    cmake-mode
    go-mode
    haskell-mode
    java-mode
    nix-mode
    rust-mode
    tuareg-mode) . eglot-ensure))

(use-package elisp-slime-nav
  :diminish
  :commands elisp-slime-nav-mode)

(use-package flymake
  :ensure nil
  :hook (prog-mode . flymake-mode))

(use-package gdb-mi
  :ensure nil
  :bind
  (("C-c c d" . gdb)
   ("C-c g r" . gdb-restore-windows)
   ("C-c g m" . gdb-display-memory-buffer)
   ("C-c g a" . gdb-display-disassembly-buffer))
  :init
  ;; Force gdb-mi to not dedicate any windows
  (advice-add 'gdb-display-buffer
              :around (lambda (orig-fun &rest r)
                        (let ((window (apply orig-fun r)))
                          (set-window-dedicated-p window nil)
                          window)))
  (advice-add 'gdb-set-window-buffer
              :around (lambda (orig-fun name &optional ignore-dedicated window)
                        (funcall orig-fun name ignore-dedicated window)
                        (set-window-dedicated-p window nil)))
  :config
  (setq gdb-many-windows t
        gdb-non-stop-setting t
        gdb-show-changed-values t
        gdb-show-main t
        gdb-stack-buffer-addresses t
        gdb-stack-buffer-locations t
        gdb-switch-when-another-stopped t
        gdb-thread-buffer-addresses t
        gdb-thread-buffer-arguments t
        gdb-thread-buffer-locations t
        gdb-thread-buffer-verbose-names t
        gdb-use-colon-colon-notation t))

(use-package go-eldoc
  :after go-mode
  :functions
  (go-eldoc-setup)
  :preface
  (defun go-eldoc-setup-hook ()
    (go-eldoc-setup))
  :hook
  (go-mode . go-eldoc-setup-hook))

(use-package go-mode
  :mode ("\\.go\\'" . go-mode)
  :bind
  (:map go-mode-map
   ("M-." . godef-jump)
   ("C-c C-c" . compile))
  :defines
  (gofmt-command
   go-mode-map)
  :functions
  (godef-jump
   gofmt-before-save)
  :preface
  (defun go-mode-setup-hook ()
    (setq tab-width 4)
    (setq gofmt-command "goimports")
    (setq compile-command "go build -v && go test -v && go vet")
    (add-hook 'before-save-hook #'gofmt-before-save))
  :hook
  (go-mode . go-mode-setup-hook))

(use-package google-c-style
  :functions
  (google-set-c-style
   google-make-newline-indent)
  :preface
  (defun c-mode-common-setup-hook ()
    (google-set-c-style)
    (google-make-newline-indent)
    (c-add-style "my-c-style"
                 '("Google"
                   (tab-width . 4)
                   (c-basic-offset . 4)
                   (indent-tabs-mode . nil)
                   (c-auto-newline . nil)
                   (c-electric-flag . t)
                   (c-offsets-alist . ((access-label . -)
                                       (case-label . 0)
                                       (inlambda . 0)
                                       (statement-case-intro . +)
                                       (statement-case-open . 0)
                                       (member-init-intro . +)))))
    (c-set-style "my-c-style")
    (local-unset-key (kbd "C-c ."))
    (flymake-mode +1)
    (modern-c++-font-lock-mode +1))
  :hook
  (c-mode-common . c-mode-common-setup-hook))

(use-package haskell-mode
  :hook (haskell-mode . (lambda () (setq tab-width 4)))
  :mode ("\\.hs\\'" . haskell-mode))

(use-package ielm
  :ensure nil
  :commands ielm
  :hook
  (ielm-mode . (lambda () (setq show-trailing-whitespace nil)))
  :config
  (setq ielm-header "")
  (setq ielm-prompt "=> "))

(use-package inf-clojure
  :disabled t
  :hook
  (clojure-mode . inf-clojure-minor-mode))

(use-package ksp-mode
  :mode ("\\.ksp\\'" . ksp-mode))

(use-package lisp-mode
  :defer t
  :ensure nil
  :commands
  (lisp-indent-defform
   lisp-indent-specform)
  :hook
  ((lisp-mode emacs-lisp-mode)
   . (lambda () (add-hook 'after-save-hook #'check-parens nil t)))
  :defines
  (calculate-lisp-indent-last-sexp)
  :preface
  (defvar elisp-mode-hook-list
    '(emacs-lisp-mode-hook
      ielm-mode-hook))

  (defun elisp-mode-setup-hook ()
    "Elisp mode."
    (elisp-slime-nav-mode +1))

  (defun redefine-lisp-indent-function (indent-point state)
    "Redefine \\='lisp-indent-function (INDENT-POINT STATE)."
    (let ((normal-indent (current-column))
          (orig-point (point)))
      (goto-char (1+ (elt state 1)))
      (parse-partial-sexp (point) calculate-lisp-indent-last-sexp 0 t)
      (cond
       ((and (elt state 2)
             (or (not (looking-at "\\sw\\|\\s_"))
                 (looking-at ":")))
        (if (not (> (save-excursion (forward-line 1) (point))
                    calculate-lisp-indent-last-sexp))
            (progn (goto-char calculate-lisp-indent-last-sexp)
                   (beginning-of-line)
                   (parse-partial-sexp (point)
                                       calculate-lisp-indent-last-sexp 0 t)))
        (backward-prefix-chars)
        (current-column))
       ((and (save-excursion
               (goto-char indent-point)
               (skip-syntax-forward " ")
               (not (looking-at ":")))
             (save-excursion
               (goto-char orig-point)
               (looking-at ":")))
        (save-excursion
          (goto-char (+ 2 (elt state 1)))
          (current-column)))
       (t
        (let ((function (buffer-substring (point)
                                          (progn (forward-sexp 1) (point))))
              method)
          (setq method (or (function-get (intern-soft function)
                                         'lisp-indent-function)
                           (get (intern-soft function) 'lisp-indent-hook)))
          (cond ((or (eq method 'defun)
                     (and (null method)
                          (> (length function) 3)
                          (string-match "\\`def" function)))
                 (lisp-indent-defform state indent-point))
                ((integerp method)
                 (lisp-indent-specform method state
                                       indent-point normal-indent))
                (method
                 (funcall method indent-point state))))))))

  :init
  (dolist (hook elisp-mode-hook-list)
    (add-hook hook #'elisp-mode-setup-hook)
    (add-hook hook (lambda ()
                     (setq-local lisp-indent-function
                                 #'redefine-lisp-indent-function)))))

(use-package magit
  :bind
  (("C-x g"   . magit-status)
   ("C-c m b" . magit-blame-addition)
   ("C-c m l" . magit-log-buffer-file)))

(use-package markdown-ts-mode
  :mode (("\\`README\\.md\\'" . gfm-mode)
         ("\\.md\\'"          . markdown-ts-mode)
         ("\\.markdown\\'"    . markdown-ts-mode))
  :config
  (require 'markdown-ts-mode-x))

(use-package mic-paren
  :hook
  ((lisp-mode emacs-lisp-mode clojure-mode scheme-mode) . paren-activate))

(use-package modern-cpp-font-lock
  :diminish
  :hook
  (c++-mode . modern-c++-font-lock-mode))

(use-package nix-mode
  :mode "\\.nix\\'")

(use-package paredit
  :diminish
  :defines
  (paredit-mode-map)
  :hook
  ((lisp-mode emacs-lisp-mode clojure-mode scheme-mode) . paredit-mode)
  :config
  (eval-after-load 'paredit
    ;; need a binding that works in the terminal
    '(define-key paredit-mode-map (kbd "M-)") 'paredit-forward-slurp-sexp)))

(use-package paredit-everywhere
  :diminish
  :hook
  (prog-mode . paredit-everywhere-mode))

(use-package plantuml-mode
  :commands plantuml-mode
  :defines
  (plantuml-executable-path
   plantuml-default-exec-mode)
  :config
  (setq plantuml-executable-path "plantuml"
        plantuml-default-exec-mode 'executable))

(use-package python-black
  :hook (python-mode . python-black-on-save-mode-enable-dwim))

(use-package qml-mode
  :mode ("\\.qml\\'" . qml-mode))

(use-package rainbow-delimiters
  :hook
  ((lisp-mode emacs-lisp-mode clojure-mode scheme-mode) . rainbow-delimiters-mode))

(use-package rust-mode
  :mode ("\\.rs\\'" . rust-mode)
  :config
  (setq electric-indent-mode +1))

(use-package slime
  :commands slime-mode
  :defines
  (inferior-lisp-program
   slime-contribs)
  :config
  (setq inferior-lisp-program "sbcl" ;;"lx86cl64"
        slime-contribs '(slime-fancy)))

(use-package swift-mode
  :mode ("\\.swift\\'" . swift-mode))

(use-package toml-mode
  :mode ("\\.toml\\'" . toml-mode))

(use-package tuareg
  :mode ("\\.ml[ily]?$" . tuareg-mode))

(use-package typescript-mode
  :mode ("\\.ts\\'" "\\.tsx\\'")
  :defines
  (typescript-indent-level)
  :init
  (setq typescript-indent-level 2))

(use-package xref
  :ensure nil
  :bind
  (:map xref--xref-buffer-mode-map
   ("C-j" . xref-show-location-at-point)))

(provide 'setup-dev)
;;; setup-dev.el ends here
