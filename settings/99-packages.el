;;; 99-packages.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(let ((dir (expand-file-name "packages" minimal-emacs-user-directory)))
  (dolist (file (directory-files dir t "\\.el$"))
    (load file)))

(provide '99-packages)
;;; 99-packages.el ends here
