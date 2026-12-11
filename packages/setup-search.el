;;; setup-search.el --- -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(use-package consult-codesearch
  :disabled t
  :bind
  (("C-c h f" . consult-codesearch-find-file)
   ("C-c h t" . consult-codesearch)
   ("C-c h I" . consult-codesearch-build-index)
   :map minibuffer-local-map
   ("C-c h" . consult-history)
   ("C-c s" . embark-export)))

(use-package consult-tgrep
  :vc (consult-tgrep :url "https://github.com/youngker/consult-tgrep.el"
                     :branch "main"
                     :rev :newest)
  :bind
  (("C-c h i" . consult-tgrep-index)
   ("C-c h s" . consult-tgrep-search)
   ("C-c h t" . consult-tgrep-search)
   ("C-c h S" . consult-tgrep-serve)
   :map minibuffer-local-map
   ("C-c h" . consult-history)
   ("C-c s" . embark-export)))

(use-package eopengrok
  :disabled t
  :bind
  (("C-c s i" . eopengrok-create-index)
   ("C-c s I" . eopengrok-create-index-with-enable-projects)
   ("C-c s d" . eopengrok-find-definition)
   ("C-c s f" . eopengrok-find-file)
   ("C-c s s" . eopengrok-find-reference)
   ("C-c s t" . eopengrok-find-text)
   ("C-c s h" . eopengrok-find-history)
   ("C-c s c" . eopengrok-find-custom)
   ("C-c s b" . eopengrok-resume)))

(use-package helm-codesearch
  :disabled t
  :bind
  (("C-c h f" . helm-codesearch-find-file)
   ("C-c h t" . helm-codesearch-find-pattern)
   ("C-c h I" . helm-codesearch-create-csearchindex)))

(provide 'setup-search)
;;; setup-search.el ends here
