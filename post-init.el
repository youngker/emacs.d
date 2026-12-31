;;; post-init.el -*- lexical-binding: t; -*-

;; minimal-emacs.d/init.el reads only ~/.authinfo.gpg.  Set this before the
;; settings are loaded, since packages look up credentials.
(setopt auth-sources '("~/.authinfo" "~/.authinfo.gpg"))

(let ((dir (expand-file-name "settings" minimal-emacs-user-directory)))
  (dolist (file (directory-files dir t "\\.el$"))
    (load file)))

;;; post-init.el ends here
