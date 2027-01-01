;;; setup-terminal.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(use-package clipetty
  :diminish
  :hook
  (after-init . global-clipetty-mode))

(use-package eshell
  :ensure nil
  :defines
  (eshell-highlight-prompt
   eshell-prompt-function
   eshell-prompt-regexp)
  :functions
  (magit-get-current-branch
   eshell/pwd)
  :preface
  (defun my-eshell-prompt-function ()
    (require 'magit)
    (concat
     "\n"
     (propertize (user-login-name) 'face '(:foreground "#D08770")) " at "
     (propertize (system-name) 'face '(:foreground "#EBCB8B")) " in "
     (propertize (abbreviate-file-name (eshell/pwd)) 'face '(:foreground "#A3BE8C"))
     (and (magit-get-current-branch)
          (concat " on " (propertize (magit-get-current-branch) 'face '(:foreground "#B48EAD")))) "\n$ "))
  :hook
  (eshell-mode . (lambda () (setq show-trailing-whitespace nil)))
  :config
  (setq eshell-highlight-prompt nil
        eshell-prompt-function 'my-eshell-prompt-function
        eshell-prompt-regexp "^$ "))

(use-package ghostel
  :commands
  ghostel
  :bind
  (("C-x m"   . ghostel)
   ("C-c v c" . ghostel-new)
   ("C-c v l" . ghostel-list-buffers)
   ("C-c v n" . ghostel-next)
   ("C-c v p" . ghostel-previous)
   ("C-c v r" . rename-buffer)
   ("C-c v v" . ghostel-project)
   ("C-c v L" . ghostel-project-list-buffers))
  :custom
  ;; Name buffers after their directory: *ghostel: ~/src/foo*
  (ghostel-buffer-name-function #'ghostel-buffer-name-by-directory)
  :hook
  ;; Without it every step of a Hangul syllable is sent to the shell.
  ((ghostel-mode . ghostel-ime-mode)
   (ghostel-mode . (lambda ()
                     (setq-local global-hl-line-mode nil)
                     (setq show-trailing-whitespace nil)))))

(use-package term
  :ensure nil
  :preface
  ;; from xterm-frobs.el
  (defvar xterm-screen-dcs-encapsulation
    (not (null (or (getenv "STY")
                   (save-match-data
                     (string-match "^screen\\(\\|-.*\\)$"
                                   (or (getenv "TERM") "dumb")))))))

  (defun xterm-send-escape-sequence (string)
    (cond ((and xterm-screen-dcs-encapsulation
                (save-match-data (string-match "\e[P\\\\]" string)))
           (save-match-data
             (let ((pos 0)
                   (substrings nil))
               (while (string-match "\e\\(P\\|\\\\\\)" string pos)
                 (setq substrings
                       (cons "\e\\"
                             (cons (substring string pos (match-beginning 1))
                                   (cons "\eP" substrings))))
                 (setq pos (match-beginning 1)))
               (setq substrings (cons (substring string pos) substrings))
               (setq string (mapconcat 'identity (nreverse substrings) "")))))
          (xterm-screen-dcs-encapsulation
           (setq string (format "\eP%s\e\\" string))))
    (send-string-to-terminal string))

  (defun terminal-title-hook ()
    (if (not window-system)
        (xterm-send-escape-sequence
         (format "\e]2;%s\a"
                 (concat (system-name) ": "
                         (if (buffer-file-name)
                             (abbreviate-file-name (buffer-file-name))
                           (buffer-name)))))))
  :init
  (setq frame-title-format
        '((:eval (system-name)) ": "
          (:eval (if (buffer-file-name)
                     (abbreviate-file-name (buffer-file-name)) "%b"))))
  :hook
  (post-command . terminal-title-hook))

(use-package vterm
  :ensure nil
  :commands
  (vterm)
  :hook
  (vterm-mode . (lambda ()
                  (setq-local global-hl-line-mode nil)
                  (setq show-trailing-whitespace nil))))

(provide 'setup-terminal)
;;; setup-terminal.el ends here
