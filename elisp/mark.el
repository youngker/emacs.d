;;; mark.el --- Export, edit and publish Confluence pages with kovetskiy/mark  -*- lexical-binding: t; -*-

;; Version: 0.2.0
;; Package-Requires: ((emacs "27.1"))
;; Keywords: tools, convenience, wp

;;; Commentary:

;; mark.el wraps the `mark' CLI (https://github.com/kovetskiy/mark) so that
;; Confluence pages can be exported to Markdown, edited in Emacs and
;; published back.
;;
;; Credentials
;; -----------
;; Base URL, user and API token are resolved like this:
;;
;;   URL   : `mark-base-url', else `mark-authinfo-host'
;;   user  : `mark-user',     else the `login' of the authinfo entry
;;   token : `mark-token',    else the `password' of the authinfo entry
;;
;; Authinfo entry example (~/.authinfo or ~/.authinfo.gpg):
;;
;;   machine https://your-org.atlassian.net/wiki login you@example.com password API_TOKEN
;;
;; Minimal setup (user/token from authinfo):
;;
;;   (require 'mark)
;;   (setq mark-authinfo-host "https://your-org.atlassian.net/wiki")
;;   (add-hook 'markdown-mode-hook #'mark-mode)
;;
;; Or set everything in init.el (not recommended for the token):
;;
;;   (setq mark-base-url "https://your-org.atlassian.net/wiki"
;;         mark-user     "you@example.com"
;;         mark-token    "API_TOKEN")        ; string or function
;;
;; Commands
;; --------
;;   M-x mark-export-page        mark export (single page)       C-c m e
;;   M-x mark-export-recursive   mark export --recursive         C-c m r
;;                               (C-u N = --depth N)
;;   M-x mark-publish            mark publish --files FILE       C-c m p
;;   M-x mark-publish-dry-run    mark publish --dry-run          C-c m d

;;; Code:

(require 'auth-source)
(require 'subr-x)
(require 'seq)
(require 'ansi-color)

(defgroup mark nil
  "Export and publish Confluence pages using the mark CLI."
  :group 'tools
  :prefix "mark-")

(defcustom mark-executable "~/go/bin/mark"
  "Name or path of the mark executable."
  :type 'string)

(defcustom mark-base-url nil
  "Confluence base URL, e.g. \"https://org.atlassian.net/wiki\".
When nil, `mark-authinfo-host' is used as the URL."
  :type '(choice (const nil) string))

(defcustom mark-authinfo-host nil
  "The `machine' value to look up in authinfo.
Also used as the base URL when `mark-base-url' is nil."
  :type '(choice (const nil) string))

(defcustom mark-user nil
  "Confluence user name (e-mail on Cloud).  When nil, taken from authinfo."
  :type '(choice (const nil) string))

(defcustom mark-token nil
  "Confluence API token.  A string or a function returning a string.
When nil, taken from authinfo."
  :type '(choice (const nil) string function))

(defcustom mark-credentials-method 'args
  "How credentials are handed to mark.
`args' : -b/-u/-p command line options (works with every mark version, but
         the token is visible in `ps' while mark runs).
`env'  : environment variables listed in `mark-env-variables' (token is not
         visible in `ps', but mark must read those variable names)."
  :type '(choice (const env) (const args)))

(defcustom mark-env-variables
  '(("MARK_BASE_URL" . :url)
    ("MARK_USERNAME" . :user)
    ("MARK_USER" . :user)
    ("MARK_PASSWORD" . :token)
    ("MARK_PASS" . :token))
  "Environment variables set when `mark-credentials-method' is `env'.
Each element is (NAME . KEY), KEY being :url, :user or :token.
Both the old and the new variable names are set; unknown ones are harmless."
  :type '(alist :key-type string
                :value-type (choice (const :url) (const :user) (const :token))))

(defcustom mark-export-directory (expand-file-name "~/confluence/")
  "Default directory for exported Markdown files."
  :type 'directory)

(defcustom mark-export-extra-args nil
  "Extra arguments appended to every `mark export' call.
Example: (\"--relative-links\")."
  :type '(repeat string))

(defcustom mark-publish-extra-args nil
  "Extra arguments appended to every `mark publish' call.
Example: (\"--attach-referenced\")."
  :type '(repeat string))

(defcustom mark-open-after-export t
  "If non-nil, visit the exported file / directory after a successful export."
  :type 'boolean)

(defconst mark--buffer-name "*mark*")

;;;; Credentials

(defun mark--normalize-url (host)
  "Return HOST as a URL with a scheme and without trailing slash."
  (string-remove-suffix
   "/" (if (string-match-p "\\`https?://" host) host (concat "https://" host))))

(defun mark--secret (s)
  "Return secret S, calling it if it is a function."
  (if (functionp s) (funcall s) s))

(defun mark--auth-lookup (hosts)
  "Search authinfo for the first of HOSTS.  Return (USER . TOKEN) or nil."
  (catch 'found
    (dolist (h hosts)
      (let ((entry (car (apply #'auth-source-search
                               :host h :max 1 :require '(:secret)
                               (when mark-user (list :user mark-user))))))
        (when entry
          (throw 'found (cons (plist-get entry :user)
                              (mark--secret (plist-get entry :secret)))))))))

(defun mark--credentials ()
  "Return a plist (:url URL :user USER :token TOKEN)."
  (let* ((user mark-user)
         (token (mark--secret mark-token))
         (hosts (delete-dups (delq nil (list mark-authinfo-host mark-base-url)))))
    (when (and (or (null user) (null token) (null hosts)))
      (unless hosts
        (setq hosts (list (read-string "Confluence URL (authinfo machine): "))))
      (when (or (null user) (null token))
        (let ((found (mark--auth-lookup hosts)))
          (unless found
            (user-error "No usable authinfo entry for %s (set `mark-user'/`mark-token' or add one)"
                        (string-join hosts ", ")))
          (setq user (or user (car found))
                token (or token (cdr found))))))
    (unless (and user token)
      (user-error "Confluence user or token is missing"))
    (list :url (mark--normalize-url (or mark-base-url (car hosts)))
          :user user
          :token token)))

;;;; Process handling

(defun mark--filter (proc string)
  "Insert STRING from PROC into its buffer, handling ANSI colours."
  (when (buffer-live-p (process-buffer proc))
    (with-current-buffer (process-buffer proc)
      (let ((moving (= (point) (process-mark proc)))
            (inhibit-read-only t))
        (save-excursion
          (goto-char (process-mark proc))
          (let ((start (point)))
            (insert string)
            (ansi-color-apply-on-region start (point)))
          (set-marker (process-mark proc) (point)))
        (when moving (goto-char (process-mark proc)))))))

(defun mark--run (subcommand args &optional on-success)
  "Run `mark SUBCOMMAND ARGS...' with credentials.
ON-SUCCESS is called without arguments when mark exits with 0.
`default-directory' is the working directory."
  (unless (executable-find mark-executable)
    (user-error "Cannot find executable `%s'" mark-executable))
  (let* ((creds (mark--credentials))
         ;; With --url, mark takes the base URL from it: no -b then.
         (use-url (member "--url" args))
         (base-args (unless use-url
                      (list "-b" (plist-get creds :url))))
         (cred-args (when (eq mark-credentials-method 'args)
                      (append base-args
                              (list "-u" (plist-get creds :user)
                                    "-p" (plist-get creds :token)))))
         (full-args (append (list subcommand) cred-args args))
         ;; What we display never contains the token.
         (shown-args (append (list subcommand)
                             (when cred-args
                               (append base-args
                                       (list "-u" (plist-get creds :user)
                                             "-p" "****")))
                             args))
         (process-environment
          (if (eq mark-credentials-method 'env)
              (append (mapcar (lambda (e)
                                (format "%s=%s" (car e) (plist-get creds (cdr e))))
                              (seq-remove (lambda (e)
                                            (and use-url (eq (cdr e) :url)))
                                          mark-env-variables))
                      process-environment)
            process-environment))
         (buf (get-buffer-create mark--buffer-name))
         (dir default-directory))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (setq default-directory dir)
        (insert (format "$ %s %s\n\n" mark-executable
                        (mapconcat #'shell-quote-argument shown-args " ")))
        (special-mode)))
    (display-buffer buf)
    (let ((proc
           (make-process
            :name "mark"
            :buffer buf
            :command (cons mark-executable full-args)
            :connection-type 'pipe
            :noquery t
            :filter #'mark--filter
            :sentinel (mark--make-sentinel subcommand on-success))))
      ;; Make sure output is inserted after the command line header.
      (set-marker (process-mark proc)
                  (with-current-buffer buf (point-max)) buf)
      proc)))

(defun mark--last-line (buf)
  "Return the last non-empty output line of BUF (before the status footer)."
  (with-current-buffer buf
    (save-excursion
      (goto-char (point-max))
      (let (line)
        (while (and (not line) (not (bobp)))
          (forward-line -1)
          (let ((s (string-trim (buffer-substring (line-beginning-position)
                                                  (line-end-position)))))
            (unless (or (string-empty-p s) (string-prefix-p "[mark " s)
                        (string-prefix-p "$ " s))
              (setq line s))))
        line))))

(defun mark--make-sentinel (subcommand on-success)
  "Return a process sentinel for SUBCOMMAND calling ON-SUCCESS on exit 0."
  (lambda (proc _event)
    (when (memq (process-status proc) '(exit signal))
      (let* ((buf (process-buffer proc))
             (code (process-exit-status proc))
             (ok (and (eq (process-status proc) 'exit) (zerop code))))
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (let ((inhibit-read-only t))
              (goto-char (point-max))
              (insert (format "\n[mark %s: %s]\n" subcommand
                              (if ok "finished"
                                (format "FAILED, exit status %s" code)))))
            (dolist (w (get-buffer-window-list buf nil t))
              (set-window-point w (point-max))))
          (if ok
              (display-buffer buf)
            ;; Errors must be seen: pop the buffer up and echo the last line.
            (pop-to-buffer buf)))
        (if ok
            (message "mark %s: finished" subcommand)
          (message "mark %s failed (exit %s): %s" subcommand code
                   (or (and (buffer-live-p buf) (mark--last-line buf))
                       "see *mark* buffer")))
        (when (and ok on-success)
          (funcall on-success))))))

;;;; Export

(defun mark--page-args (target)
  "Return mark export arguments selecting TARGET (page ID or page URL)."
  (cond
   ((string-match-p "\\`[0-9]+\\'" target) (list "--page-id" target))
   ((string-match-p "\\`https?://" target) (list "--url" target))
   (t (user-error "Give a numeric page ID or a page URL"))))

(defun mark--read-target ()
  "Prompt for a page ID or URL."
  (string-trim (read-string "Confluence page URL or ID: "
                            (let ((k (ignore-errors (current-kill 0 t))))
                              (and k (string-match-p "\\`https?://" k) k)))))

(defun mark--default-file-name (target)
  "Return a default file name for exported TARGET."
  (cond ((string-match-p "\\`[0-9]+\\'" target) (concat target ".md"))
        ((string-match "/pages/\\([0-9]+\\)" target)
         (concat (match-string 1 target) ".md"))
        (t "index.md")))

;;;###autoload
(defun mark-export-page ()
  "Export a single Confluence page to a Markdown file."
  (interactive)
  (let* ((target (mark--read-target))
         (file (expand-file-name
                (read-file-name "Export to file: " mark-export-directory nil nil
                                (mark--default-file-name target))))
         (default-directory (progn (make-directory (file-name-directory file) t)
                                   (file-name-directory file))))
    (mark--run "export"
               (append (mark--page-args target)
                       (list "--output" file)
                       mark-export-extra-args)
               (when mark-open-after-export
                 (lambda () (find-file file))))))

;;;###autoload
(defun mark-export-recursive (&optional depth)
  "Export a Confluence page and its descendants into a directory.
With numeric prefix argument DEPTH, pass --depth DEPTH (the page itself counts
as level 1); otherwise every level is exported."
  (interactive "P")
  (let* ((target (mark--read-target))
         (dir (file-name-as-directory
               (expand-file-name
                (read-directory-name "Export tree to: " mark-export-directory))))
         (default-directory (progn (make-directory dir t) dir)))
    (mark--run "export"
               (append (mark--page-args target)
                       (list "--recursive" "--output" dir)
                       (when depth
                         (list "--depth" (number-to-string
                                          (prefix-numeric-value depth))))
                       mark-export-extra-args)
               (when mark-open-after-export
                 (lambda () (dired dir))))))

;;;; Publish

(defun mark--publish (extra)
  "Save the current buffer and run mark publish with EXTRA arguments."
  (unless buffer-file-name
    (user-error "Current buffer is not visiting a file"))
  (when (buffer-modified-p)
    (save-buffer))
  (let* ((file (expand-file-name buffer-file-name))
         (default-directory (file-name-directory file)))
    (mark--run "publish"
               (append (list "--files" file) mark-publish-extra-args extra))))

;;;###autoload
(defun mark-publish ()
  "Save the current buffer and publish it to Confluence."
  (interactive)
  (when (y-or-n-p (format "Publish %s to Confluence? "
                          (file-name-nondirectory (or buffer-file-name ""))))
    (mark--publish nil)))

;;;###autoload
(defun mark-publish-dry-run ()
  "Save the current buffer and run `mark publish --dry-run'."
  (interactive)
  (mark--publish (list "--dry-run")))

;;;; Minor mode

(defvar mark-command-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "e") #'mark-export-page)
    (define-key map (kbd "r") #'mark-export-recursive)
    (define-key map (kbd "p") #'mark-publish)
    (define-key map (kbd "d") #'mark-publish-dry-run)
    map)
  "Keymap for mark commands, bound under `C-c m' in `mark-mode'.")

(defvar mark-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c m") mark-command-map)
    map)
  "Keymap for `mark-mode'.")

;;;###autoload
(define-minor-mode mark-mode
  "Minor mode for Markdown exported from / published to Confluence."
  :lighter " Mark"
  :keymap mark-mode-map)

(provide 'mark)
;;; mark.el ends here
