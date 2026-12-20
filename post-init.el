;;; post-init.el -*- lexical-binding: t; -*-

(let ((dir (expand-file-name "settings" minimal-emacs-user-directory)))
  (dolist (file (directory-files dir t "\\.el$"))
    (load file)))

;;; post-init.el ends here
