;;; 50-ewm.el -*- lexical-binding: t; -*-

(defun my/ewm-toggle-fullscreen ()
  "Toggle fullscreen for an application, or zoom the current Emacs window.
`ewm-toggle-fullscreen' does nothing when an Emacs buffer has focus."
  (interactive)
  (let ((saved (frame-parameter nil 'my/ewm-zoom)))
    (cond
     ((derived-mode-p 'ewm-surface-mode) (ewm-toggle-fullscreen))
     ((not (one-window-p t))
      (set-frame-parameter nil 'my/ewm-zoom (current-window-configuration))
      ;; Side windows refuse to become the only window otherwise.
      (let ((ignore-window-parameters t))
        (delete-other-windows)))
     (saved
      (set-frame-parameter nil 'my/ewm-zoom nil)
      (set-window-configuration saved)))))

(when (require 'ewm nil t)
  ;; Exiting Emacs closes every application of the session, so always ask.
  (setopt confirm-kill-emacs #'yes-or-no-p)
  ;; EWM does not guess a scale for HiDPI monitors, the default is 1.0.
  (setopt ewm-output-config
          '(("DP-1" :scale 1.25)
            ("DP-2" :scale 1.25)
            ("HDMI-A-1" :scale 1.25)))
  (setopt ewm-input-config
          '((touchpad :natural-scroll t :tap t)
            (keyboard :repeat-delay 250 :repeat-rate 30
                      ;; EWM ignores :xkb-options unless :xkb-layouts is set.
                      :xkb-layouts "us"
                      :xkb-options "caps:ctrl_modifier")))
  (define-keymap :keymap ewm-mode-map
    "M-<return>"   #'ewm-launch-app
    "M-S-<return>" (lambda () (interactive)
                     (start-process "ghostty" nil "ghostty"))
    "M-h" (ewm-key #'ewm-focus-left :repeat)
    "M-j" (ewm-key #'ewm-focus-down :repeat)
    "M-k" (ewm-key #'ewm-focus-up :repeat)
    "M-l" (ewm-key #'ewm-focus-right :repeat)
    "M-<right>" (ewm-key #'ewm-frame-right :fullscreen :repeat)
    "M-<left>"  (ewm-key #'ewm-frame-left :fullscreen :repeat)
    "M-o" (ewm-key #'ewm-overview-toggle :fullscreen)
    "M-z" (ewm-key #'my/ewm-toggle-fullscreen :fullscreen)
    "M-t" #'ewm-floating-toggle
    "M-q" #'delete-window)
  (dotimes (i 9)
    (keymap-set ewm-mode-map (format "M-%d" (1+ i))
                (ewm-key #'ewm-frame-select :fullscreen))))

(provide '50-ewm)
;;; 50-ewm.el ends here
