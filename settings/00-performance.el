;;; 00-performance.el -*- lexical-binding: t; -*-
;;; Commentary:
;;; Code:

(add-hook 'emacs-startup-hook
          (lambda ()
            (message "Loading done %s with %d gc."
                     (format "%.2f seconds"
                             (float-time
                              (time-subtract after-init-time before-init-time)))
                     gcs-done)))

(provide '00-performance)
;;; 00-performance.el ends here
