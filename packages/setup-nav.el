;;; setup-nav.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(use-package consult
  :after vertico
  :functions
  (consult-line)
  :preface
  (defun consult-occur ()
    (interactive)
    (consult-line (thing-at-point 'symbol)))
  :bind
  (("C-x C-i" . consult-imenu)
   ("C-x b"   . consult-buffer)
   ("C-x f"   . consult-recent-file)
   ("C-x r l" . consult-bookmark)
   ("C-c h o" . consult-occur)
   ("C-c h m" . consult-multi-occur)
   ("C-c h r" . consult-ripgrep)
   ("C-c h l" . consult-flymake)
   ("C-c h e" . consult-compile-error)
   ("C-c h x" . consult-xref)
   ("M-g M-g" . consult-goto-line))
  :custom
  (consult-async-refresh-delay 0.1)
  (consult-async-input-throttle 0)
  (consult-async-input-debounce 0)
  (xref-show-definitions-function 'consult-xref)
  (xref-show-xrefs-function 'consult-xref))

(use-package embark
  :bind
  (("C-c b ." . embark-act)
   ("C-c b ;" . embark-dwin))
  :init
  (setq prefix-help-command #'embark-prefix-help-command))

(use-package embark-consult
  :demand t
  :hook
  (embark-collect-mode . consult-preview-at-point-mode))

(use-package orderless
  :after vertico
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles basic partial-completion)))))

(use-package vertico
  :defines
  (vertico-map)
  :functions
  (vertico-mode)
  :init
  (vertico-mode)
  :bind
  (:map vertico-map
   ("C-j" . vertico-insert)
   ("C-l" . vertico-directory-delete-word))
  :custom
  (vertico-cycle t)
  (vertico-resize nil))

(provide 'setup-nav)
;;; setup-nav.el ends here
