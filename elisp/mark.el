;;; mark.el --- Export and publish Confluence pages with kovetskiy/mark  -*- lexical-binding: t; -*-

;; Version: 0.3.0
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, wp

;;; Commentary:

;; A front end to the `mark' CLI (https://github.com/kovetskiy/mark): export
;; Confluence pages to Markdown, edit them in Emacs and publish them back.
;;
;; Setup
;; -----
;; Add the site to a file listed in `auth-sources':
;;
;;   machine your-org.atlassian.net login you@example.com password API_TOKEN
;;
;; That is enough for Confluence Cloud.  For Server or Data Center, also set
;; `mark-base-url'.
;;
;; Commands
;; --------
;;   M-x mark-menu               every command, with publish options
;;   M-x mark-export-page        export one page
;;   M-x mark-export-recursive   export a page and the pages beneath it
;;   M-x mark-publish            publish the current buffer
;;   M-x mark-publish-dry-run    show what would be published
;;
;; `mark-mode' binds them under C-c m:
;;
;;   (add-hook 'markdown-mode-hook #'mark-mode)

;;; Code:

(require 'ansi-color)
(require 'auth-source)
(require 'dired)
(require 'seq)
(require 'subr-x)
(require 'transient)
(require 'url)
(require 'url-parse)

;;;; Options

(defgroup mark nil
  "Export and publish Confluence pages using the mark CLI."
  :group 'tools
  :prefix "mark-")

(defcustom mark-executable "~/go/bin/mark"
  "Name or path of the mark executable."
  :type 'string)

(defcustom mark-base-url nil
  "Confluence base URL, e.g. \"https://org.atlassian.net/wiki\".
When nil, use the first *.atlassian.net entry in `auth-sources'."
  :type '(choice (const :tag "From auth-sources" nil) string))

(defcustom mark-user nil
  "Confluence user name, an e-mail address on Cloud.
When nil, use the login found in `auth-sources'."
  :type '(choice (const :tag "From auth-sources" nil) string))

(defcustom mark-token nil
  "Confluence API token, or a function returning it.
When nil, use the password found in `auth-sources'."
  :type '(choice (const :tag "From auth-sources" nil) string function))

(defcustom mark-use-gateway t
  "Whether to reach Confluence Cloud through the Atlassian API gateway.
Cloud answers \"410 Gone\" to the v1 API that mark uses on a site URL;
through the gateway mark uses the v2 API (kovetskiy/mark#1342).
This has no effect on Server and Data Center."
  :type 'boolean)

(defcustom mark-cloud-id nil
  "Cloud ID of the site, part of the gateway URL.
When nil, ask the site for it once per session."
  :type '(choice (const :tag "Ask the site" nil) string))

(defcustom mark-export-directory "~/confluence/"
  "Default directory for exported Markdown files."
  :type 'directory)

(defcustom mark-open-after-export t
  "Whether to visit the exported file or directory."
  :type 'boolean)

(defcustom mark-export-extra-args nil
  "Extra arguments for every export, e.g. (\"--relative-links\")."
  :type '(repeat string))

(defcustom mark-publish-extra-args nil
  "Extra arguments for every publish, e.g. (\"--preserve-comments\")."
  :type '(repeat string))

;;;; Site and credentials

(defvar mark--cloud-ids nil
  "Alist of (HOST . CLOUD-ID) already looked up.")

(defun mark--host (url)
  "Return the host name of URL, which may lack a scheme."
  (url-host (url-generic-parse-url (mark--normalize-url url))))

(defun mark--normalize-url (url)
  "Return URL with a scheme and without a trailing slash."
  (string-remove-suffix
   "/" (if (string-match-p "\\`https?://" url) url (concat "https://" url))))

(defun mark--cloud-host-p (host)
  "Return non-nil if HOST is a Confluence Cloud site."
  (string-suffix-p ".atlassian.net" host t))

(defun mark--fetch-cloud-id (host)
  "Ask the Confluence Cloud site HOST for its cloud ID."
  (let ((buffer (ignore-errors
                  (url-retrieve-synchronously
                   (format "https://%s/_edge/tenant_info" host) t t 15))))
    (or (when buffer
          (unwind-protect
              (with-current-buffer buffer
                (goto-char (point-min))
                (when (re-search-forward "\r?\n\r?\n" nil t)
                  (ignore-errors
                    (alist-get 'cloudId
                               (json-parse-buffer :object-type 'alist)))))
            (kill-buffer buffer)))
        (user-error "Cannot read the cloud ID of %s; set `mark-cloud-id'" host))))

(defun mark--cloud-id (host)
  "Return the cloud ID of HOST, looking it up at most once."
  (or mark-cloud-id
      (cdr (assoc host mark--cloud-ids))
      (let ((id (mark--fetch-cloud-id host)))
        (push (cons host id) mark--cloud-ids)
        id)))

(defun mark--api-url (url)
  "Return the base URL to give mark for the site at URL.
See `mark-use-gateway'."
  (let ((host (mark--host url)))
    (if (and mark-use-gateway (mark--cloud-host-p host))
        (concat "https://api.atlassian.com/ex/confluence/"
                (mark--cloud-id host))
      (mark--normalize-url url))))

(defun mark--auth-entry ()
  "Return the `auth-sources' entry of the Confluence site, or nil.
The machine may be a host name or a whole URL."
  (let ((user (and mark-user (list :user mark-user))))
    (if mark-base-url
        (car (apply #'auth-source-search
                    :host (list mark-base-url (mark--host mark-base-url))
                    :max 1 :require '(:secret) user))
      (seq-find (lambda (entry)
                  (when-let* ((host (plist-get entry :host)))
                    (mark--cloud-host-p (mark--host host))))
                (apply #'auth-source-search
                       :host t :max 100 :require '(:secret) user)))))

(defun mark--site-url (entry)
  "Return the site URL, from `mark-base-url' or the auth-source ENTRY."
  (or mark-base-url
      (when-let* ((host (plist-get entry :host)))
        (if (string-match-p "/" host)
            host
          (format "https://%s/wiki" host)))))

(defun mark--credentials ()
  "Return the site and login as a plist (:url URL :user USER :token TOKEN)."
  (let* ((entry (unless (and mark-base-url mark-user mark-token)
                  (mark--auth-entry)))
         (url (mark--site-url entry))
         (user (or mark-user (plist-get entry :user)))
         (token (or mark-token (plist-get entry :secret))))
    (unless (and url user token)
      (user-error "No Confluence login for %s in `auth-sources' %S"
                  (or mark-base-url "*.atlassian.net") auth-sources))
    (list :url (mark--api-url url)
          :user user
          :token (if (functionp token) (funcall token) token))))

(defun mark--environment (credentials)
  "Return `process-environment' with CREDENTIALS added for mark.
Unlike command line options, these do not show up in `ps'."
  (append (list (concat "MARK_BASE_URL=" (plist-get credentials :url))
                (concat "MARK_USERNAME=" (plist-get credentials :user))
                (concat "MARK_PASSWORD=" (plist-get credentials :token)))
          process-environment))

;;;; Running mark

(defconst mark--buffer-name "*mark*"
  "Name of the buffer showing the output of mark.")

(define-derived-mode mark-output-mode special-mode "Mark-Output"
  "Major mode for the output of mark.")

(defun mark--append (buffer string)
  "Append STRING to BUFFER, turning ANSI escapes into faces.
Windows and point at the end of BUFFER follow the output."
  (with-current-buffer buffer
    (let* ((inhibit-read-only t)
           (end (point-max))
           (at-end (= (point) end))
           (windows (seq-filter (lambda (window) (= (window-point window) end))
                                (get-buffer-window-list buffer nil t))))
      (save-excursion
        (goto-char end)
        (insert string)
        (ansi-color-apply-on-region end (point-max)))
      (when at-end (goto-char (point-max)))
      (dolist (window windows)
        (set-window-point window (point-max))))))

(defun mark--filter (process string)
  "Append STRING, output of PROCESS, to its buffer."
  (when (buffer-live-p (process-buffer process))
    (mark--append (process-buffer process) string)))

(defun mark--last-line (buffer)
  "Return the last non-blank line of BUFFER."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-max))
      (skip-chars-backward " \t\n")
      (buffer-substring-no-properties (line-beginning-position) (point)))))

(defun mark--finish (process subcommand on-success)
  "Report how PROCESS, running mark SUBCOMMAND, ended.
Call ON-SUCCESS, if non-nil, when it succeeded."
  (let* ((buffer (process-buffer process))
         (live (buffer-live-p buffer))
         (status (process-exit-status process))
         (ok (and (eq (process-status process) 'exit) (zerop status))))
    (if ok
        (message "mark %s: finished" subcommand)
      (message "mark %s failed (%s): %s" subcommand status
               (if live (mark--last-line buffer) "output buffer was killed")))
    (when live
      (mark--append buffer (format "\n[mark %s: %s]\n" subcommand
                                   (if ok "finished"
                                     (format "FAILED, status %s" status))))
      (unless ok (pop-to-buffer buffer)))
    (when (and ok on-success)
      (funcall on-success))))

(defun mark--prepare-buffer (command)
  "Return an empty output buffer headed by COMMAND, a list of strings."
  (let ((buffer (get-buffer-create mark--buffer-name))
        (directory default-directory))
    (when (process-live-p (get-buffer-process buffer))
      (user-error "mark is still running; see %s" mark--buffer-name))
    (with-current-buffer buffer
      (mark-output-mode)
      (setq default-directory directory)
      (let ((inhibit-read-only t))
        (erase-buffer)))
    (mark--append buffer (format "$ %s\n\n" (combine-and-quote-strings command)))
    buffer))

(defun mark--run (subcommand args &optional on-success)
  "Run mark SUBCOMMAND with ARGS in `default-directory'.
Call ON-SUCCESS without arguments once it succeeded.  Return the process."
  (let* ((program (or (executable-find mark-executable)
                      (user-error "Cannot find `%s'; see `mark-executable'"
                                  mark-executable)))
         (process-environment (mark--environment (mark--credentials)))
         (command (cons (expand-file-name program) (cons subcommand args)))
         (buffer (mark--prepare-buffer command)))
    (display-buffer buffer)
    (make-process
     :name "mark"
     :buffer buffer
     :command command
     :connection-type 'pipe
     :noquery t
     :filter #'mark--filter
     :sentinel (lambda (process _event)
                 (unless (process-live-p process)
                   (mark--finish process subcommand on-success))))))

;;;; Export

(defun mark--read-page ()
  "Read a page URL or ID, offering a URL from the kill ring as default."
  (let* ((kill (string-trim (or (ignore-errors (current-kill 0 t)) "")))
         (default (and (string-match-p "\\`https?://[^ \n]+\\'" kill)
                       (substring-no-properties kill)))
         (page (string-trim
                (read-string (format-prompt "Confluence page URL or ID" default)
                             nil nil default))))
    (unless (string-match-p "\\`\\(?:[0-9]+\\|https?://.+\\)\\'" page)
      (user-error "Not a page URL or numeric page ID: %s" page))
    page))

(defun mark--page-args (page)
  "Return the arguments selecting PAGE, a URL or an ID."
  (list (if (string-match-p "\\`[0-9]+\\'" page) "--page-id" "--url") page))

(defun mark--default-file-name (page)
  "Return a file name for the export of PAGE, a URL or an ID."
  (if (string-match "\\(?:\\`\\|/pages/\\|[?&]pageId=\\)\\([0-9]+\\)" page)
      (concat (match-string 1 page) ".md")
    "index.md"))

(defun mark--overwrite-args (path)
  "Return the arguments needed to export to PATH, a file or directory.
Ask for confirmation if that may replace existing files."
  (when (if (file-directory-p path)
            (not (directory-empty-p path))
          (file-exists-p path))
    (unless (y-or-n-p (format "%s exists; overwrite exported files? "
                              (abbreviate-file-name path)))
      (user-error "Export cancelled"))
    '("--overwrite")))

(defun mark--visit (path)
  "Visit PATH, a file or directory that mark has just written.
A buffer already visiting it is reread, unless it has unsaved changes."
  (let ((buffer (if (file-directory-p path)
                    (car (dired-buffers-for-dir path))
                  (find-buffer-visiting path))))
    (when (and buffer (or (file-directory-p path)
                          (not (buffer-modified-p buffer))))
      (with-current-buffer buffer
        (revert-buffer t t t)))
    (find-file path)))

(defun mark--export (page output &rest args)
  "Export PAGE to OUTPUT, a file or a directory name, with extra ARGS."
  (let* ((overwrite (mark--overwrite-args output))
         (default-directory (file-name-directory output)))
    (make-directory default-directory t)
    (mark--run "export"
               (append (mark--page-args page) (list "--output" output)
                       args overwrite mark-export-extra-args)
               (when mark-open-after-export
                 (lambda () (mark--visit output))))))

;;;###autoload
(defun mark-export-page (page file)
  "Export the Confluence PAGE, a URL or an ID, to the Markdown FILE."
  (interactive
   (let ((page (mark--read-page)))
     (list page
           (read-file-name "Export to file: "
                           (file-name-as-directory mark-export-directory)
                           nil nil (mark--default-file-name page)))))
  (when (or (directory-name-p file) (file-directory-p file))
    (setq file (expand-file-name (mark--default-file-name page) file)))
  (mark--export page (expand-file-name file)))

;;;###autoload
(defun mark-export-recursive (page directory &optional depth)
  "Export the Confluence PAGE and the pages beneath it into DIRECTORY.
PAGE is a URL or an ID.  With a numeric prefix argument DEPTH, export that
many levels, counting PAGE itself; otherwise export all of them."
  (interactive
   (list (mark--read-page)
         (read-directory-name "Export tree to: "
                              (file-name-as-directory mark-export-directory))
         (and current-prefix-arg (prefix-numeric-value current-prefix-arg))))
  (apply #'mark--export page
         (file-name-as-directory (expand-file-name directory))
         "--recursive"
         (when depth (list "--depth" (number-to-string depth)))))

;;;; Publish

(defun mark--menu-args ()
  "Return the options chosen in `mark-menu', if called from there."
  (when (eq transient-current-command 'mark-menu)
    (transient-args 'mark-menu)))

(defun mark--check-buffer ()
  "Signal an error unless the current buffer visits a file."
  (unless buffer-file-name
    (user-error "This buffer is not visiting a file")))

(defun mark--publish (args)
  "Save the current buffer and publish its file with ARGS."
  (when (buffer-modified-p)
    (save-buffer))
  (mark--run "publish"
             (append (list "--files" buffer-file-name)
                     (delete-dups (append mark-publish-extra-args args nil)))))

;;;###autoload
(defun mark-publish (&optional args)
  "Publish the current buffer to Confluence, after confirmation.
ARGS are extra arguments, those chosen in `mark-menu' interactively."
  (interactive (list (mark--menu-args)))
  (mark--check-buffer)
  (when (y-or-n-p (format "Publish %s to Confluence? " (buffer-name)))
    (mark--publish args)))

;;;###autoload
(defun mark-publish-dry-run (&optional args)
  "Show what publishing the current buffer would do, without doing it.
ARGS are as in `mark-publish'."
  (interactive (list (mark--menu-args)))
  (mark--check-buffer)
  (mark--publish (append args '("--dry-run"))))

;;;; Menu and minor mode

(defun mark-show-output ()
  "Show the output of the last mark command."
  (interactive)
  (pop-to-buffer (or (get-buffer mark--buffer-name)
                     (user-error "mark has not been run yet"))))

;;;###autoload (autoload 'mark-menu "mark" nil t)
(transient-define-prefix mark-menu ()
  "Export and publish Confluence pages."
  ["Publish options"
   ("-c" "Preserve inline comments" "--preserve-comments")
   ("-m" "Minor edit, notify nobody" "--minor-edit")
   ("-o" "Only if changed" "--changes-only")
   ("-v" "Version message" "--version-message=")]
  [["Publish"
    ("p" "Publish buffer" mark-publish)
    ("d" "Dry run" mark-publish-dry-run)]
   ["Export"
    ("e" "Page" mark-export-page)
    ("r" "Page tree" mark-export-recursive)]
   ["Output"
    ("o" "Show output" mark-show-output)]])

(defvar mark-command-map
  (let ((map (make-sparse-keymap)))
    (define-key map "m" #'mark-menu)
    (define-key map "e" #'mark-export-page)
    (define-key map "r" #'mark-export-recursive)
    (define-key map "p" #'mark-publish)
    (define-key map "d" #'mark-publish-dry-run)
    (define-key map "o" #'mark-show-output)
    map)
  "Keymap of mark commands, bound to \\`C-c m' in `mark-mode'.")

(defvar mark-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c m") mark-command-map)
    map)
  "Keymap for `mark-mode'.")

;;;###autoload
(define-minor-mode mark-mode
  "Minor mode for Markdown files published to Confluence.

\\{mark-mode-map}"
  :lighter " Mark")

(provide 'mark)
;;; mark.el ends here
