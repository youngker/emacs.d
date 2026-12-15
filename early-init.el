;;; early-init.el --- Early initialization -*- lexical-binding: t; -*-

(setq gc-cons-threshold (* 1024 1024 100))

(when (fboundp 'menu-bar-mode)
  (menu-bar-mode -1))
(when (fboundp 'scroll-bar-mode)
  (scroll-bar-mode -1))
(when (fboundp 'tool-bar-mode)
  (tool-bar-mode -1))

(setq default-frame-alist
      '((undecorated . t)
        (font . "Fira Code-14")
        (fullscreen . maximize)
        (vertical-scroll-bars . nil)
        (horizontal-scroll-bars . nil)))

(setq inhibit-startup-screen t
      inhibit-startup-echo-area-message user-login-name
      initial-scratch-message nil)

(when (boundp 'native-comp-async-report-warnings-errors)
  (setq native-comp-async-report-warnings-errors 'silent))

(when (eq system-type 'darwin)
  (setq frame-resize-pixelwise t))

;;; early-init.el ends here
