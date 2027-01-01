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

;; Hangul input leaves its text in the buffer and returns nil, while EWM only
;; commits what an input method returns, so application text got lost.
(defvar quail-overlay)

(defun my/ewm-hangul-commit-done (&rest _)
  "Commit the syllables finished before the one being composed."
  (when (and ewm-im--composing (overlay-buffer quail-overlay))
    (let ((end (overlay-start quail-overlay)))
      (when (> end (point-min))
        (ewm-im-commit (buffer-substring-no-properties (point-min) end)
                       ewm-im--composing)
        (delete-region (point-min) end)
        ;; The commit cleared the client's preedit, send the rest again.
        (setq ewm-im--preedit "")))))

(defun my/ewm-hangul-hand-back ()
  "Mark the key that ended the composition as EWM's, so it reaches the client.
Hangul input puts it back translated, RET for <return>, EWM needs the raw key."
  (when (and unread-command-events (atom (car unread-command-events)))
    (let ((raw (append (this-single-command-raw-keys) nil)))
      (when (seq-every-p (lambda (event)
                           (or (eq event 'ewm-im-abort)
                               (ewm-im--text-p event)
                               (seq-some (lambda (key) (eql (ewm-im--event key) event))
                                         ewm-im--raw)))
                         raw)
        (while (and unread-command-events (atom (car unread-command-events)))
          (pop unread-command-events))
        (setq unread-command-events
              (nconc (mapcar (lambda (event) (cons 'no-record event)) raw)
                     unread-command-events))))))

(defun my/ewm-hangul-return-text (text)
  "Return the last syllable for EWM to commit when TEXT is nil."
  (when (or ewm-im--composing (eq (car unread-command-events) 'ewm-im-abort))
    (my/ewm-hangul-hand-back))
  (or text
      (and ewm-im--composing
           (prog1 (append (buffer-substring-no-properties (point-min) (point-max)) nil)
             (erase-buffer)))))

(defun my/ewm-hangul-end-when-empty (&rest _)
  "Stop composing once DEL removed everything, the next DEL is the client's."
  (when (and ewm-im--composing (= (point-min) (point-max)))
    (throw 'exit-input-loop nil)))

(when (require 'ewm nil t)
  (advice-add 'hangul-insert-character :after #'my/ewm-hangul-commit-done)
  (advice-add 'hangul2-input-method :filter-return #'my/ewm-hangul-return-text)
  (advice-add 'hangul-delete-backward-char :after #'my/ewm-hangul-end-when-empty)
  ;; Exiting Emacs closes every application of the session, so always ask.
  (setopt confirm-kill-emacs #'yes-or-no-p)
  ;; EWM does not guess a scale for HiDPI monitors, the default is 1.0.
  (setopt ewm-output-config
          '(("DP-1" :scale 1.25)
            ("DP-2" :scale 1.25)
            ("HDMI-A-1" :scale 1.25)
            ;; UTM, the default of 1280x800 is stretched to the window.
            ("Virtual-1" :width 1920 :height 1080 :scale 1.0)))
  (setopt ewm-input-config
          '((touchpad :natural-scroll t :tap t)
            (keyboard :repeat-delay 250 :repeat-rate 30
              ;; EWM ignores :xkb-options unless :xkb-layouts is set.
              :xkb-layouts "us"
              :xkb-options "caps:ctrl_modifier")))
  ;; Emacs input methods serve both Emacs and applications.
  (setq pgtk-use-im-context-on-new-connection nil)
  (setopt default-input-method "korean-hangul")
  (keymap-global-set "S-SPC" #'toggle-input-method)
  ;; Applications started with an IM module (kime) need S-SPC themselves.
  (unless (getenv "GTK_IM_MODULE")
    (keymap-set ewm-mode-map "S-SPC" #'toggle-input-method))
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
