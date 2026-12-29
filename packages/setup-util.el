;;; setup-util.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(use-package auto-compile
  :functions
  (auto-compile-on-load-mode
   auto-compile-on-save-mode)
  :init
  (auto-compile-on-load-mode)
  :config
  (setq load-prefer-newer t)
  (auto-compile-on-save-mode))

(use-package autorevert
  :ensure nil
  :diminish auto-revert-mode
  :hook
  (find-file . (lambda () (auto-revert-mode))))

(use-package compile
  :ensure nil
  :bind
  ("C-c c c" . show-compilation)
  :preface
  (defun show-compilation ()
    (interactive)
    (let ((it
           (catch 'found
             (dolist (buf (buffer-list))
               (when (string-match "\\*compilation\\*" (buffer-name buf))
                 (throw 'found buf))))))
      (if it
          (display-buffer it)
        (call-interactively 'compile))))

  (defun compilation-ansi-color-process-output ()
    (ansi-color-process-output nil)
    (set (make-local-variable 'comint-last-output-start)
         (point-marker)))

  :hook (compilation-filter . compilation-ansi-color-process-output))

(use-package elogcat
  :commands elogcat)

(use-package exec-path-from-shell
  :if (equal system-type 'darwin)
  :defines
  (exec-path-from-shell-check-startup-files)
  :functions
  (exec-path-from-shell-initialize)
  :config
  (setq exec-path-from-shell-check-startup-files nil)
  (exec-path-from-shell-initialize))

(use-package recentf
  :ensure nil
  :hook
  (after-init . recentf-mode))

(use-package saveplace
  :ensure nil
  :hook
  (after-init . save-place-mode))

(use-package server
  :ensure nil
  :commands server-running-p
  :preface
  (defun my-server-reject-nested (_tty _type proc &rest _)
    "Signal an error if client PROC runs in a terminal inside Emacs."
    (when (getenv-internal "INSIDE_EMACS" (process-get proc 'env))
      (user-error "Already inside Emacs")))
  :config
  (advice-add 'server-create-tty-frame :before #'my-server-reject-nested)
  (unless (server-running-p)
    (server-start)))

(use-package subword
  :ensure nil
  :diminish
  :hook
  (prog-mode . subword-mode))

(use-package tempel
  :defines
  (tempel-path)
  :bind
  (("C-<tab>" . tempel-expand)
   :map tempel-map
   ("TAB" . tempel-next)))

(use-package tempel-collection
  :after tempel)

(provide 'setup-util)
;;; setup-util.el ends here
