;;; early-init.el --- Early initialization -*- lexical-binding: t; -*-

(setq gc-cons-threshold (* 1024 1024 100))

(push '(font . "Fira Code-14") default-frame-alist)
(push '(fullscreen . maximize) default-frame-alist)
(push '(horizontal-scroll-bars . nil) default-frame-alist)
(push '(internal-border-width . 12) default-frame-alist)
(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(undecorated . t) default-frame-alist)
(push '(vertical-scroll-bars . nil) default-frame-alist)

(setq inhibit-startup-screen t
      inhibit-startup-echo-area-message user-login-name
      initial-scratch-message nil)

(when (boundp 'native-comp-async-report-warnings-errors)
  (setq native-comp-async-report-warnings-errors 'silent))

(when (eq system-type 'darwin)
  (setq frame-resize-pixelwise t))

;;; early-init.el ends here
