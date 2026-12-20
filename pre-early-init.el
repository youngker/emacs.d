;;; pre-early-init.el -*- lexical-binding: t; -*-

(push '(font . "Fira Code-14") default-frame-alist)
(push '(fullscreen . maximize) default-frame-alist)
(push '(internal-border-width . 12) default-frame-alist)
(push '(undecorated . t) default-frame-alist)

;;; Reducing clutter in ~/.emacs.d by redirecting files to ~/.emacs.d/var/
;; NOTE: This must be placed in 'pre-early-init.el'.
(setq user-emacs-directory (expand-file-name "var/" minimal-emacs-user-directory))
(setq package-user-dir (expand-file-name "elpa" user-emacs-directory))

(when (and (fboundp 'startup-redirect-eln-cache)
           (featurep 'native-compile))
  (startup-redirect-eln-cache
   (expand-file-name "eln-cache/" user-emacs-directory)))

;;; pre-early-init.el ends here
