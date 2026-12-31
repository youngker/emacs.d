;;; jira.el --- Browse and edit Jira issues with ankitpokhrel/jira-cli  -*- lexical-binding: t; -*-

;; Version: 0.2.0
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience

;;; Commentary:

;; jira.el is a thin Emacs frontend for jira-cli
;; (https://github.com/ankitpokhrel/jira-cli).
;;
;; Setup
;; -----
;; 1. Install jira-cli (go install github.com/ankitpokhrel/jira-cli/cmd/jira@latest).
;; 2. Add the site to a file listed in `auth-sources':
;;
;;      machine your-org.atlassian.net login you@example.com password API_TOKEN
;;
;; 3. In init.el:
;;
;;      (use-package jira
;;        :ensure nil
;;        :load-path "~/.emacs.d/elisp"
;;        :commands (jira-menu)
;;        :bind-keymap ("C-c j" . jira-command-map)
;;        :custom
;;        (jira-project "PROJ"))
;;
;;    Server, login and token come from the *.atlassian.net entry.  For a
;;    self-hosted Jira, also set `jira-server'.
;;
;; 4. Run M-x jira-init once.  It runs `jira init' non-interactively and
;;    writes the jira-cli config file (server, login, project).
;;
;; The token is passed to jira-cli through the JIRA_API_TOKEN environment
;; variable, never on the command line.
;;
;; M-x jira-menu shows every command; ? opens it in list and view buffers.
;;
;; Commands (prefix C-c j)
;; -----------------------
;;   l  `jira-list'              issue list (C-u: ask for a JQL query)
;;   p  `jira-switch-project'    list scope: one project or ALL (`jira-projects')
;;   E  `jira-epics'             list epics
;;   C  `jira-epic-issues'       list the issues of an epic (E in list/view)
;;   v  `jira-view'              show an issue
;;   e  `jira-edit-description'  edit the description in a buffer
;;   s  `jira-edit-summary'      edit the title
;;   c  `jira-comment'           add a comment
;;   m  `jira-move'              change status
;;   t  `jira-worklog'           log time spent (asks start time; C-u: + estimate)
;;   n  `jira-create'            create an issue
;;   N  `jira-create-subtask'    create a sub-task of an issue
;;   w  `jira-copy-key'          copy the issue key
;;   i  `jira-init'              create the jira-cli config file
;;
;; Commands taking an issue key use the key of the list line or view buffer
;; and otherwise ask for it, offering a key-like text at point (PROJ-123) as
;; the default answer.  If `jira-project' is set you can type just the
;; number (123).

;;; Code:

(require 'auth-source)
(require 'subr-x)
(require 'seq)
(require 'tabulated-list)
(require 'ansi-color)
(require 'transient)
(require 'url-parse)

(declare-function org-read-date "org")

;;;; Options

(defgroup jira nil
  "Emacs frontend for jira-cli."
  :group 'tools
  :prefix "jira-")

;;;;; Connection and jira-cli config

(defcustom jira-executable "jira"
  "Name or path of the jira-cli executable."
  :type 'string)

(defcustom jira-server nil
  "Jira server URL, e.g. \"https://org.atlassian.net\".
This is the Jira URL itself: no /wiki suffix (that is Confluence).
When nil, use the first *.atlassian.net entry in `auth-sources'."
  :type '(choice (const :tag "From auth-sources" nil) string))

(defcustom jira-login nil
  "Jira login, an e-mail address on Cloud.
When nil, use the login found in `auth-sources'."
  :type '(choice (const :tag "From auth-sources" nil) string))

(defcustom jira-installation "cloud"
  "Installation type for `jira-init': \"cloud\" or \"local\"."
  :type '(choice (const "cloud") (const "local")))

(defcustom jira-board nil
  "Default board name for `jira-init'.  Nil omits the --board flag."
  :type '(choice (const nil) string))

(defcustom jira-config-file nil
  "Path of a jira-cli config file, passed as --config.  Nil uses the default."
  :type '(choice (const nil) file))

(defcustom jira-token nil
  "Jira API token, or a function returning it.
When nil, use the password found in `auth-sources'."
  :type '(choice (const :tag "From auth-sources" nil) string function))

(defcustom jira-auth-type "basic"
  "Value of JIRA_AUTH_TYPE: `basic' (Cloud API token), `bearer' (PAT) ..."
  :type 'string)

;;;;; Projects and issues

(defcustom jira-project nil
  "Default project key.
Used by `jira-init', as -p for `jira-list' and to expand bare issue numbers.
Nil uses the project in the jira-cli config."
  :type '(choice (const nil) string))

(defcustom jira-projects nil
  "Project keys you work with, e.g. (\"APTEAM\" \"OPS\" \"WEB\").
When non-nil, `jira-list' shows all of them at once (scope ALL) and
`jira-switch-project' switches between them.  A bare issue number then asks
which project it belongs to."
  :type '(repeat string))

(defcustom jira-states '("To Do" "In Progress" "In Review" "Done")
  "Candidate status names offered by `jira-move'."
  :type '(repeat string))

(defcustom jira-issue-types '("Task" "Bug" "Story" "Epic")
  "Candidate issue types offered by `jira-create'."
  :type '(repeat string))

(defcustom jira-subtask-type "하위 작업"
  "Issue type name used by `jira-create-subtask'.
Jira Cloud calls it \"Sub-task\"; localized or customised sites may differ."
  :type 'string)

(defcustom jira-start-date-field nil
  "Field set by `jira-set-start-date': a field key or a field name.
It must be listed under issue.fields.custom in the jira-cli config."
  :type '(choice (const nil) string))

(defcustom jira-end-date-field nil
  "Field set by `jira-set-end-date'.  See `jira-start-date-field'."
  :type '(choice (const nil) string))

;;;;; List

(defcustom jira-default-jql
  "assignee = currentUser() AND resolution = Unresolved"
  "JQL query used by `jira-list'.  Nil or empty means the jira-cli default.
A trailing ORDER BY clause is allowed: it is converted to --order-by."
  :type '(choice (const nil) string))

(defcustom jira-order-by "updated"
  "Field passed as --order-by to `jira issue list'.  Nil uses the default.
Overridden by an ORDER BY clause in the JQL.  jira-cli sorts descending
unless told otherwise."
  :type '(choice (const nil) string))

(defcustom jira-epics-jql "issuetype = Epic AND resolution = Unresolved"
  "JQL query used by `jira-epics' to list epics."
  :type 'string)

(defcustom jira-list-page-size 100
  "Number of issues fetched per page by `jira-list' (Jira allows at most 100).
Press M in the list buffer to load the next page."
  :type 'integer)

(defcustom jira-list-group-by-project t
  "If non-nil, `jira-list' groups issues by project.
The order of projects follows `jira-projects'; within a project the order
from the server (see `jira-order-by') is kept.  Toggle with G."
  :type 'boolean)

;;;;; View and editing

(defcustom jira-view-comments 10
  "Number of comments shown by `jira-view'.  0 shows none."
  :type 'integer)

(defcustom jira-view-show-worklog t
  "If non-nil, `jira-view' appends time tracking and worklog entries.
They are read from the raw JSON of the issue, which costs one extra
jira-cli call per view.  Jira only embeds the first 20 worklogs in an issue."
  :type 'boolean)

(defcustom jira-prefill-description t
  "If non-nil, `jira-edit-description' pre-fills the current description.
This only works when jira-cli returns the description as plain text.  When it
cannot, the buffer starts empty and the whole description gets replaced."
  :type 'boolean)

(defcustom jira-worklog-ask-started t
  "If non-nil, `jira-worklog' always asks for the start time.
The default answer is the current time, so RET alone logs work as of now.
When nil, the start time is only asked with a prefix argument."
  :type 'boolean)

;;;; Internal state

(defconst jira--key-regexp "\\`[A-Z][A-Z0-9_]*-[0-9]+\\'"
  "Regexp matching a whole issue key such as PROJ-123.")

(defconst jira--list-buffer "*jira-list*"
  "Name of the main issue list buffer.")

(defvar jira--jql-history nil
  "Minibuffer history of JQL queries.")

(defvar jira--scope nil
  "Current list scope: a project key, \"ALL\", or nil for the default.")

(defvar-local jira-list--jql nil "JQL query of this list buffer.")
(defvar-local jira-list--scope nil "Project scope of this list buffer.")
(defvar-local jira-list--epic nil "Epic key whose issues this buffer lists.")
(defvar-local jira-list--entries nil "Issues fetched so far, in server order.")
(defvar-local jira-list--group nil "Non-nil when grouping by project.")
(defvar-local jira-list--next nil "Offset of the next page, or nil.")
(defvar-local jira-view--key nil "Issue key shown in this view buffer.")
(defvar-local jira-compose--submit nil "(FUNCTION . ALLOW-EMPTY) for submit.")

;;;; Utilities

(defun jira--scope ()
  "Return the effective list scope: a project key or \"ALL\"."
  (or jira--scope
      (if jira-projects "ALL" jira-project)))

(defun jira--last-line (text)
  "Return the last non-empty line of TEXT."
  (or (car (last (split-string (string-trim text) "\n" t))) ""))

(defun jira--output-note (text &optional prefix)
  "Return \" (PREFIX<last line of TEXT>)\", or \"\" when TEXT is blank."
  (if (string-blank-p text)
      ""
    (concat " (" prefix (jira--last-line text) ")")))

(defun jira--read-nonempty (prompt what &optional initial)
  "Read a string with PROMPT and INITIAL, trimmed.  Refuse empty WHAT."
  (let ((s (string-trim (read-string prompt initial))))
    (when (string-empty-p s)
      (user-error "Empty %s" what))
    s))

(defun jira--parse-json (text)
  "Parse JSON TEXT into alists and lists, or return nil."
  (when (fboundp 'json-parse-string)
    (condition-case nil
        (json-parse-string text :object-type 'alist :array-type 'list
                           :null-object nil :false-object nil)
      (error nil))))

(defun jira--project-of (key)
  "Return the project part of issue KEY."
  (car (split-string key "-")))

(defun jira--key-number (key)
  "Return the numeric part of issue KEY."
  (if (string-match "-\\([0-9]+\\)\\'" key)
      (string-to-number (match-string 1 key))
    0))

;;;; Site and credentials

(defun jira--host (url)
  "Return the host name of URL, which may lack a scheme."
  (url-host (url-generic-parse-url
             (if (string-match-p "\\`https?://" url)
                 url
               (concat "https://" url)))))

(defun jira--auth-entry ()
  "Return the `auth-sources' entry of the Jira site, or nil.
The machine may be a host name or a whole URL."
  (let ((user (and jira-login (list :user jira-login))))
    (if jira-server
        (car (apply #'auth-source-search
                    :host (list (jira--host jira-server) jira-server)
                    :max 1 :require '(:secret) user))
      (seq-find (lambda (entry)
                  (when-let* ((host (plist-get entry :host)))
                    (string-suffix-p ".atlassian.net" (jira--host host) t)))
                (apply #'auth-source-search
                       :host t :max 100 :require '(:secret) user)))))

(defun jira--server ()
  "Return the Jira server URL without a trailing slash, or nil."
  (if jira-server
      (string-remove-suffix "/" jira-server)
    (when-let* ((host (plist-get (jira--auth-entry) :host)))
      (concat "https://" (jira--host host)))))

(defun jira--login ()
  "Return the Jira login, or nil."
  (or jira-login (plist-get (jira--auth-entry) :user)))

(defun jira--token ()
  "Return the API token, or nil."
  (let ((token (or jira-token (plist-get (jira--auth-entry) :secret))))
    (if (functionp token) (funcall token) token)))

;;;; Running jira-cli

(defun jira--report-error (args text code)
  "Show the failure of `jira ARGS' (output TEXT, exit CODE)."
  (let ((buf (get-buffer-create "*jira-error*"))
        (shown (mapcar (lambda (a) (truncate-string-to-width a 80 nil nil "..."))
                       args)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "$ %s %s\n[exit status %s]\n\n%s\n"
                        jira-executable
                        (mapconcat #'shell-quote-argument shown " ")
                        code text))
        (special-mode)
        (goto-char (point-min))))
    (pop-to-buffer buf)
    (message "jira failed (exit %s): %s" code (jira--last-line text))))

(defun jira--process-environment ()
  "Return `process-environment' with the variables jira-cli needs."
  (let ((token (jira--token)))
    (append (when token
              (list (concat "JIRA_API_TOKEN=" token)
                    (concat "JIRA_AUTH_TYPE=" jira-auth-type)))
            (list "NO_COLOR=1")
            process-environment)))

(defun jira--run (args callback)
  "Run jira-cli with ARGS asynchronously.
On success CALLBACK is called with the output string.  On failure the error
is shown in the *jira-error* buffer."
  (let* ((program (or (executable-find jira-executable)
                      (user-error "Cannot find `%s'; see `jira-executable'"
                                  jira-executable)))
         (process-environment (jira--process-environment))
         (out (generate-new-buffer " *jira-out*"))
         (proc
          (make-process
           :name "jira"
           :buffer out
           :command (append (list (expand-file-name program))
                            (when jira-config-file
                              (list "--config"
                                    (expand-file-name jira-config-file)))
                            args)
           :connection-type 'pipe
           :noquery t
           :sentinel
           (lambda (proc _event)
             (when (memq (process-status proc) '(exit signal))
               (let ((code (process-exit-status proc))
                     (ok (and (eq (process-status proc) 'exit)
                              (zerop (process-exit-status proc))))
                     (text (ansi-color-filter-apply
                            (with-current-buffer out (buffer-string)))))
                 (kill-buffer out)
                 (if ok
                     (funcall callback text)
                   (jira--report-error args text code))))))))
    ;; No command here reads stdin; if jira-cli prompts anyway it gets EOF
    ;; and fails with a message instead of hanging.
    (process-send-eof proc)))

(defun jira--run-and-refresh (key args fmt &rest fmt-args)
  "Run jira-cli with ARGS, then show FMT with FMT-ARGS and refresh KEY's views."
  (jira--run args
             (lambda (_text)
               (apply #'message fmt fmt-args)
               (jira--refresh-views key))))

;;;; jira-cli config files

(defun jira--config-path ()
  "Return the jira-cli config file that is in effect."
  (expand-file-name
   (or jira-config-file
       (getenv "JIRA_CONFIG_FILE")
       "~/.config/.jira/.config.yml")))

(defun jira--main-project ()
  "Return the project whose config is the main jira-cli config file."
  (or jira-project (car jira-projects)))

(defun jira--project-config (project)
  "Return the jira-cli config file name for PROJECT.
The main project uses the config in effect; any other project PROJ uses a
file next to it with \"-PROJ\" added to the name."
  (let ((main (jira--config-path)))
    (if (equal project (jira--main-project))
        main
      (concat (file-name-sans-extension main) "-" project
              (file-name-extension main t)))))

(defun jira--yaml-value (name entry)
  "Return the value of key NAME in the YAML list item ENTRY, or nil."
  (when (string-match (format "^[ -]*%s: *\\(.*\\)$" name) entry)
    (let ((v (string-trim (match-string 1 entry) "[ \t\r\"']+" "[ \t\r\"']+")))
      (unless (string-empty-p v) v))))

(defun jira--config-subtask-type (file)
  "Return the sub-task issue type listed in the jira-cli config FILE, or nil.
Like jira-cli itself, prefer the handle of the type over its name."
  (when (file-readable-p file)
    (with-temp-buffer
      (insert-file-contents file)
      (let ((case-fold-search nil))
        (when (and (re-search-forward "^issue:" nil t)
                   (re-search-forward "^\\( +\\)types: *\r?$" nil t))
          (let ((indent (length (match-string 1)))
                (beg (point)))
            (forward-line 1)
            (while (and (not (eobp))
                        (or (looking-at-p " *- ")
                            (> (current-indentation) indent)))
              (forward-line 1))
            (seq-some (lambda (entry)
                        (and (equal (jira--yaml-value "subtask" entry) "true")
                             (or (jira--yaml-value "handle" entry)
                                 (jira--yaml-value "name" entry))))
                      (split-string (buffer-substring beg (point))
                                    "^ *- " t))))))))

(defun jira--field-key (config field)
  "Return the field key meant by FIELD, a key or a name listed in CONFIG."
  (if (string-match-p "\\`\\(customfield_[0-9]+\\|duedate\\)\\'" field)
      field
    (let (keys)
      (with-temp-buffer
        (insert-file-contents config)
        (dolist (entry (split-string (buffer-string) "^ *- " t))
          (let ((key (jira--yaml-value "key" entry))
                (name (jira--yaml-value "name" entry)))
            (when (and key name (string= (downcase name) (downcase field)))
              (push key keys)))))
      (cond ((null keys) (user-error "No field named %s in %s" field config))
            ((cdr keys)
             (user-error "Several fields are named %s; set one of these keys: %s"
                         field (string-join (nreverse keys) ", ")))
            (t (car keys))))))

(defun jira--date-config (config key)
  "Return a copy of CONFIG that lists field KEY under a unique name.
jira-cli takes field names only and writes to every field of a name, and it
edits only listed fields, which \"duedate\" is not.  The copy gets an entry
named \"jira-el-date\" for KEY and is written next to CONFIG."
  (let ((copy (concat (file-name-sans-extension config) "-jira-el.yml")))
    (with-temp-buffer
      (insert-file-contents config)
      (let ((case-fold-search nil))
        (unless (re-search-forward "^\\( +\\)custom: *\\(\\[\\]\\)? *\r?$" nil t)
          (user-error "No issue.fields.custom in %s" config))
        (when (match-beginning 2)
          (delete-region (match-beginning 2) (match-end 2)))
        (let ((indent (if (looking-at "\r?\n\\( *\\)- ")
                          (match-string 1)
                        (concat (match-string 1) "    "))))
          (end-of-line)
          (insert "\n" indent "- name: jira-el-date\n"
                  indent "  key: " key "\n"
                  indent "  schema:\n"
                  indent "    datatype: date")))
      (write-region nil nil copy nil 'silent))
    copy))

;;;; Issue keys

(defun jira--pick-project ()
  "Return the project for a bare issue number, asking if there are several."
  (let* ((scope (jira--scope))
         (default (if (member scope jira-projects) scope jira-project)))
    (cond ((cdr jira-projects)
           (completing-read "Project: " jira-projects nil t nil nil
                            (or default (car jira-projects))))
          (jira-projects (car jira-projects))
          (jira-project)
          (t (user-error "Set `jira-project' to use bare issue numbers")))))

(defun jira--normalize-key (s)
  "Return S as an issue key, expanding a bare number with the project."
  (let ((s (upcase (string-trim s))))
    (cond ((string-match-p jira--key-regexp s) s)
          ((string-match-p "\\`[0-9]+\\'" s)
           (concat (upcase (jira--pick-project)) "-" s))
          (t (user-error "Not an issue key: %s" s)))))

(defun jira--key-at-point ()
  "Return the issue key of the list line or view buffer, or nil."
  (or (and (derived-mode-p 'jira-list-mode) (tabulated-list-get-id))
      jira-view--key))

(defun jira--text-key-at-point ()
  "Return text that looks like an issue key at point, or nil.
Only used as a default answer: things like UTF-8 look like keys too."
  (let ((case-fold-search nil))
    (save-excursion
      (skip-chars-backward "A-Za-z0-9_-")
      (when (looking-at "[A-Z][A-Z0-9_]*-[0-9]+\\b")
        (match-string-no-properties 0)))))

(defun jira--read-key ()
  "Return an issue key from the list/view buffer, or ask for one."
  (or (jira--key-at-point)
      (jira--normalize-key
       (read-string (if (or jira-project jira-projects)
                        "Issue key or number: "
                      "Issue key: ")
                    (jira--text-key-at-point)))))

;;;; Compose buffer

(defvar jira-compose-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'jira-compose-submit)
    (define-key map (kbd "C-c C-k") #'jira-compose-cancel)
    map)
  "Keymap for `jira-compose-mode'.")

(define-derived-mode jira-compose-mode text-mode "Jira-Compose"
  "Mode for writing text sent to Jira.")

(defun jira--compose (title initial submit &optional allow-empty)
  "Open a buffer to write TITLE, pre-filled with INITIAL.
C-c C-c calls SUBMIT with the text.  Empty text is refused unless
ALLOW-EMPTY."
  (let ((buf (generate-new-buffer (format "*jira: %s*" title))))
    (with-current-buffer buf
      (jira-compose-mode)
      (insert (or initial ""))
      (goto-char (point-min))
      (setq jira-compose--submit (cons submit allow-empty))
      (setq header-line-format
            (concat " " (replace-regexp-in-string "%" "%%" title)
                    "  --  C-c C-c: send, C-c C-k: cancel")))
    (pop-to-buffer buf)))

(defun jira-compose-submit ()
  "Send the text of this buffer to Jira."
  (interactive)
  (pcase-let ((text (string-trim-right (buffer-string)))
              (`(,fn . ,allow-empty) jira-compose--submit))
    (when (and (not allow-empty) (string-blank-p text))
      (user-error "Empty text"))
    (quit-window t)
    (funcall fn text)))

(defun jira-compose-cancel ()
  "Discard this buffer."
  (interactive)
  (quit-window t)
  (message "jira: cancelled"))

;;;; Key maps

(defconst jira--issue-bindings
  '(("c" . jira-comment)
    ("e" . jira-edit-description)
    ("s" . jira-edit-summary)
    ("m" . jira-move)
    ("t" . jira-worklog)
    ("N" . jira-create-subtask)
    ("d" . jira-set-due-date)
    ("a" . jira-assign)
    ("b" . jira-set-start-date)
    ("f" . jira-set-end-date)
    ("w" . jira-copy-key))
  "Bindings for commands acting on one issue, shared by every key map.")

(defun jira--make-map (parent &rest bindings)
  "Return a key map with PARENT, `jira--issue-bindings' and BINDINGS.
Each of BINDINGS is a list of (KEY . COMMAND) pairs; later ones win."
  (let ((map (make-sparse-keymap)))
    (when parent
      (set-keymap-parent map parent))
    (dolist (b (apply #'append jira--issue-bindings bindings))
      (define-key map (kbd (car b)) (cdr b)))
    map))

(defvar jira-list-mode-map
  (jira--make-map tabulated-list-mode-map
                  '(("RET" . jira-view)
                    ("g" . jira-list-refresh)
                    ("/" . jira-list-search)
                    ("P" . jira-switch-project)
                    ("G" . jira-list-toggle-group)
                    ("E" . jira-epic-issues)
                    ("M" . jira-list-more)
                    ("?" . jira-menu)
                    ("+" . jira-create)))
  "Keymap for `jira-list-mode'.")

(defvar jira-view-mode-map
  (jira--make-map special-mode-map
                  '(("g" . jira-view-refresh)
                    ("?" . jira-menu)
                    ("E" . jira-epic-issues)))
  "Keymap for `jira-view-mode'.")

(defvar jira-command-map
  (jira--make-map nil
                  '(("l" . jira-list)
                    ("p" . jira-switch-project)
                    ("v" . jira-view)
                    ("E" . jira-epics)
                    ("C" . jira-epic-issues)
                    ("n" . jira-create)
                    ("i" . jira-init)
                    ("?" . jira-menu)))
  "Keymap for jira commands.  Bind it, e.g. to `C-c j'.")

;;;; Issue list

;;;;; Fetching and parsing

(defun jira--clean-cell (s)
  "Return S as a single line of text for a list column."
  (string-trim (replace-regexp-in-string "[\t\r\n]+" " " (or s ""))))

(defun jira--issue-entry (issue)
  "Return the tabulated list entry of ISSUE (parsed JSON), or nil."
  (let ((key (alist-get 'key issue))
        (f (alist-get 'fields issue)))
    (when (and (stringp key) (string-match-p jira--key-regexp key))
      (list key
            (vector key
                    (jira--clean-cell (alist-get 'summary f))
                    (jira--clean-cell (alist-get 'name (alist-get 'status f)))
                    (jira--clean-cell
                     (alist-get 'displayName (alist-get 'assignee f))))))))

(defun jira--parse-list (text)
  "Parse the --raw JSON TEXT of an issue list into list entries, or nil."
  (let ((obj (jira--parse-json text)))
    (condition-case nil
        (delq nil (mapcar #'jira--issue-entry
                          (or (alist-get 'issues obj) obj)))
      (error nil))))

(defun jira--split-order-by (jql)
  "Split a trailing ORDER BY clause off JQL.
Return (JQL FIELD DIRECTION).  FIELD and DIRECTION are nil when absent."
  (let ((case-fold-search t))
    (if (and jql
             (string-match
              "[ \t]+ORDER[ \t]+BY[ \t]+\\([A-Za-z_.\"]+\\)\\(?:[ \t]+\\(ASC\\|DESC\\)\\)?[ \t]*\\'"
              jql))
        (list (substring jql 0 (match-beginning 0))
              (match-string 1 jql)
              (and (match-string 2 jql) (upcase (match-string 2 jql))))
      (list jql nil nil))))

(defun jira--paginate-args (from)
  "Return the --paginate arguments for a page starting at offset FROM."
  (list "--paginate" (format "%d:%d" (or from 0) jira-list-page-size)))

(defun jira--list-args (jql &optional scope from)
  "Return the `jira issue list' arguments for JQL within SCOPE, from FROM.
SCOPE is a project key, or \"ALL\" for every project in `jira-projects'
\(done with a project clause in the JQL and no -p, as jira-cli does for
`-q\"project IS NOT EMPTY\"')."
  (pcase-let* ((scope (or scope (jira--scope)))
               (all (and (equal scope "ALL") jira-projects t))
               (project (cond (all nil)
                              ((equal scope "ALL") jira-project)
                              (t scope)))
               (`(,where ,field ,dir) (jira--split-order-by jql))
               (where (string-trim (or where "")))
               (field (or field jira-order-by)))
    (when all
      (let ((clause (format "project in (%s)" (string-join jira-projects ", "))))
        (setq where (if (string-empty-p where)
                        clause
                      (concat clause " AND (" where ")")))))
    (append (list "issue" "list" "--raw")
            (jira--paginate-args from)
            (when project (list "-p" project))
            (when field (list "--order-by" field))
            (when (equal dir "ASC") (list "--reverse"))
            (unless (string-empty-p where) (list "-q" where)))))

(defun jira--epic-args (epic from)
  "Return the `jira epic list' arguments for the issues of EPIC at offset FROM."
  (append (list "epic" "list" epic "--raw")
          (jira--paginate-args from)
          (list "-p" (jira--project-of epic))))

(defun jira--fetch-args (buf jql from)
  "Return the jira-cli arguments that fill list buffer BUF."
  (let ((epic (buffer-local-value 'jira-list--epic buf)))
    (if epic
        (jira--epic-args epic from)
      (jira--list-args jql (buffer-local-value 'jira-list--scope buf) from))))

;;;;; Ordering

(defun jira--key< (a b)
  "Sort predicate for list entries A and B: by project, then issue number."
  (let ((pa (jira--project-of (car a)))
        (pb (jira--project-of (car b))))
    (if (string= pa pb)
        (< (jira--key-number (car a)) (jira--key-number (car b)))
      (string< pa pb))))

(defun jira--project-rank (project)
  "Return the position of PROJECT in `jira-projects' (unknown ones last)."
  (or (seq-position jira-projects project) (length jira-projects)))

(defun jira--arrange (entries)
  "Return ENTRIES grouped by project when grouping is on in this buffer."
  (if jira-list--group
      (sort (copy-sequence entries)
            (lambda (a b)
              (let* ((pa (jira--project-of (car a)))
                     (pb (jira--project-of (car b)))
                     (ra (jira--project-rank pa))
                     (rb (jira--project-rank pb)))
                (if (= ra rb) (string< pa pb) (< ra rb)))))
    entries))

(defun jira--list-redisplay ()
  "Redisplay the entries of this list buffer."
  (setq tabulated-list-entries (jira--arrange jira-list--entries))
  (tabulated-list-print t))

;;;;; Mode and buffers

(define-derived-mode jira-list-mode tabulated-list-mode "Jira-List"
  "Major mode listing Jira issues.
\\{jira-list-mode-map}"
  (setq tabulated-list-format
        [("Key" 12 jira--key<) ("Summary" 64 t) ("Status" 14 t) ("Assignee" 18 t)])
  (setq tabulated-list-padding 1)
  (tabulated-list-init-header))

(defun jira--list-fetch (buf jql &optional from)
  "Fill list buffer BUF with the issues matching JQL, starting at offset FROM.
With a non-zero FROM the issues are appended to those already shown."
  (let ((from (or from 0)))
    (message "jira: loading issues...")
    (jira--run
     (jira--fetch-args buf jql from)
     (lambda (text)
       (when (buffer-live-p buf)
         (with-current-buffer buf
           (let ((new (jira--parse-list text)))
             (setq jira-list--entries
                   (if (> from 0) (append jira-list--entries new) new))
             (setq jira-list--next
                   (when (>= (length new) jira-list-page-size)
                     (+ from jira-list-page-size)))
             (jira--list-redisplay)
             (if new
                 (message "jira: %d issues%s" (length jira-list--entries)
                          (if jira-list--next " (more available: press M)" ""))
               (message "jira: no issues parsed%s"
                        (jira--output-note text "output: "))))))))))

(defun jira--refresh-list ()
  "Reload the main issue list buffer, if it exists."
  (let ((l (get-buffer jira--list-buffer)))
    (when (buffer-live-p l)
      (jira--list-fetch l (buffer-local-value 'jira-list--jql l)))))

(defun jira--open-list (jql &optional name epic)
  "Open an issue list buffer NAME (default `jira--list-buffer') for JQL.
With EPIC, an issue key, list the issues of that epic instead."
  (let ((buf (get-buffer-create (or name jira--list-buffer)))
        (scope (jira--scope)))
    (with-current-buffer buf
      (jira-list-mode)
      (setq jira-list--jql jql
            jira-list--scope scope
            jira-list--epic epic
            jira-list--group (and (not epic) jira-list-group-by-project)))
    (pop-to-buffer-same-window buf)
    (jira--list-fetch buf jql)))

;;;;; Commands

;;;###autoload
(defun jira-list (&optional ask)
  "List Jira issues using `jira-default-jql' in the current project scope.
With prefix argument ASK, prompt for a JQL query."
  (interactive "P")
  (jira--open-list
   (if ask
       (read-string "JQL (empty = jira-cli default): "
                    jira-default-jql 'jira--jql-history)
     jira-default-jql)))

;;;###autoload
(defun jira-epics (&optional ask)
  "List epics in the current project scope, using `jira-epics-jql'.
With prefix argument ASK, prompt for the JQL query."
  (interactive "P")
  (jira--open-list
   (if ask
       (read-string "Epic JQL: " jira-epics-jql 'jira--jql-history)
     jira-epics-jql)
   "*jira-epics*"))

;;;###autoload
(defun jira-epic-issues (&optional key)
  "List the issues that belong to epic KEY."
  (interactive)
  (let ((key (or key (jira--read-key))))
    (jira--open-list nil (format "*jira-epic: %s*" key) key)))

(defun jira-list-search ()
  "Prompt for a JQL query and list the matching issues."
  (interactive)
  (jira-list t))

;;;###autoload
(defun jira-switch-project ()
  "Choose the project scope of the issue list: one project or ALL.
Keeps the current JQL when called from the list buffer."
  (interactive)
  (when (and (derived-mode-p 'jira-list-mode) jira-list--epic)
    (user-error "The project scope does not apply to the issues of an epic"))
  (let* ((choices (append (when jira-projects '("ALL"))
                          jira-projects
                          (and jira-project
                               (not (member jira-project jira-projects))
                               (list jira-project))))
         (choice (upcase
                  (string-trim
                   (if choices
                       (completing-read "Project scope: " choices nil nil nil
                                        nil (jira--scope))
                     (read-string "Project key: "))))))
    (when (string-empty-p choice)
      (user-error "Empty project"))
    (setq jira--scope choice)
    (jira--open-list (if (derived-mode-p 'jira-list-mode)
                         jira-list--jql
                       jira-default-jql))))

(defun jira-list-more ()
  "Load the next page of issues and append it to the list."
  (interactive)
  (unless jira-list--next
    (user-error "No more issues"))
  (jira--list-fetch (current-buffer) jira-list--jql jira-list--next))

(defun jira-list-toggle-group ()
  "Toggle grouping of the issue list by project."
  (interactive)
  (setq jira-list--group (not jira-list--group))
  (jira--list-redisplay)
  (message "jira: grouping by project %s" (if jira-list--group "on" "off")))

(defun jira-list-refresh ()
  "Reload the issue list."
  (interactive)
  (jira--list-fetch (current-buffer) jira-list--jql))

;;;; Issue view

;;;;; Rendering

(defun jira--adf-text (node)
  "Return the plain text of NODE, a string or an Atlassian Document Format tree."
  (cond ((stringp node) node)
        ((not (consp node)) "")
        ((assq 'type node)
         (or (alist-get 'text node)
             (mapconcat #'jira--adf-text (alist-get 'content node)
                        (if (equal (alist-get 'type node) "doc") " " ""))))
        (t (mapconcat #'jira--adf-text node " "))))

(defun jira--short-time (s)
  "Shorten the Jira timestamp S to \"YYYY-MM-DD HH:MM\"."
  (if (stringp s)
      (replace-regexp-in-string "T" " " (substring s 0 (min 16 (length s))))
    "?"))

(defun jira--format-worklog-entry (w)
  "Return one line describing worklog W."
  (let ((c (string-trim (jira--adf-text (alist-get 'comment w)))))
    (format "%s  %-8s %s%s"
            (jira--short-time (alist-get 'started w))
            (or (alist-get 'timeSpent w) "")
            (or (alist-get 'displayName (alist-get 'author w)) "")
            (if (string-empty-p c) "" (concat "  - " c)))))

(defun jira--format-worklog (raw)
  "Return a text section with time tracking and worklogs from RAW JSON, or nil."
  (let* ((fields (alist-get 'fields (jira--parse-json raw)))
         (tt (alist-get 'timetracking fields))
         (wl (alist-get 'worklog fields))
         (logs (alist-get 'worklogs wl))
         (total (alist-get 'total wl)))
    (when (or tt logs)
      (concat
       "\n\nTime tracking / Worklog\n-----------------------\n"
       (when tt
         (format "Original estimate: %s    Remaining: %s    Logged: %s\n"
                 (or (alist-get 'originalEstimate tt) "-")
                 (or (alist-get 'remainingEstimate tt) "-")
                 (or (alist-get 'timeSpent tt) "-")))
       (if logs
           (concat
            (mapconcat #'jira--format-worklog-entry logs "\n")
            "\n"
            (if (and (numberp total) (> total (length logs)))
                (format "(showing %d of %d worklogs)\n" (length logs) total)
              ""))
         "No worklogs.\n")))))

(defun jira--split-subtasks (block)
  "Return BLOCK, the rendered sub-task paragraph, with one sub-task per line.
A new entry starts at an issue key that follows the two bullets of the
previous entry, so keys mentioned in a summary do not split it."
  (let* ((text (replace-regexp-in-string
                "\\([A-Z][A-Z0-9_]*-\\) *\n *\\([0-9]\\)" "\\1\\2" block))
         (text (string-trim
                (replace-regexp-in-string "[ \t\n]+" " " text)))
         (case-fold-search nil)
         (start 0)
         (pos 0)
         entries)
    (while (string-match "•\\|\\_<[A-Z][A-Z0-9_]*-[0-9]+ " text pos)
      (let ((beg (match-beginning 0)))
        (setq pos (match-end 0))
        (when (and (/= (aref text beg) ?•)
                   (>= (seq-count (lambda (c) (= c ?•))
                                  (substring text start beg))
                       2))
          (push (substring text start beg) entries)
          (setq start beg))))
    (push (substring text start) entries)
    (mapconcat (lambda (e) (concat "  " (string-trim e)))
               (nreverse entries) "\n")))

(defun jira--tidy-view-text (text)
  "Put each sub-task of the plain issue view TEXT on its own line.
jira-cli renders the sub-task list as one Markdown paragraph, so the
entries run together and wrap at arbitrary places."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let ((case-fold-search nil))
      (when (and (re-search-forward "^ *-+ [0-9]+ Subtasks -+ *$" nil t)
                 (re-search-forward "^ *SUBTASKS *$" nil t))
        (forward-line 1)
        (while (looking-at-p "[ \t]*$")
          (forward-line 1))
        (let ((beg (point)))
          (while (not (looking-at-p "[ \t]*$"))
            (forward-line 1))
          (let ((block (delete-and-extract-region beg (point))))
            (insert (jira--split-subtasks block) "\n")))))
    (buffer-string)))

;;;;; Mode and buffers

(define-derived-mode jira-view-mode special-mode "Jira-View"
  "Major mode showing one Jira issue.
\\{jira-view-mode-map}")

(defun jira--view-buffer-name (key)
  "Return the view buffer name for KEY."
  (format "*jira-issue: %s*" key))

(defun jira--append-worklog (buf key)
  "Append the worklog section of issue KEY to view buffer BUF."
  (jira--run
   (list "issue" "view" key "--raw")
   (lambda (raw)
     (let ((section (jira--format-worklog raw)))
       (when (and section (buffer-live-p buf))
         (with-current-buffer buf
           (let ((inhibit-read-only t))
             (save-excursion
               (goto-char (point-max))
               (insert section)))))))))

(defun jira--view-fetch (buf key)
  "Fill view buffer BUF with issue KEY."
  (jira--run
   (append (list "issue" "view" key "--plain")
           (when (> jira-view-comments 0)
             (list "--comments" (number-to-string jira-view-comments))))
   (lambda (text)
     (when (buffer-live-p buf)
       (with-current-buffer buf
         (let ((inhibit-read-only t)
               (line (line-number-at-pos)))
           (erase-buffer)
           (insert (jira--tidy-view-text text))
           (goto-char (point-min))
           (forward-line (1- line))))
       (when jira-view-show-worklog
         (jira--append-worklog buf key))))))

(defun jira--refresh-views (key)
  "Refresh the view buffer of KEY and the issue list, if they exist."
  (let ((v (get-buffer (jira--view-buffer-name key))))
    (when (buffer-live-p v)
      (jira--view-fetch v key)))
  (jira--refresh-list))

;;;;; Commands

;;;###autoload
(defun jira-view (&optional key)
  "Show Jira issue KEY."
  (interactive)
  (let* ((key (or key (jira--read-key)))
         (buf (get-buffer-create (jira--view-buffer-name key))))
    (with-current-buffer buf
      (unless (derived-mode-p 'jira-view-mode)
        (jira-view-mode)
        (let ((inhibit-read-only t))
          (insert "Loading...\n")))
      (setq jira-view--key key))
    (pop-to-buffer buf)
    (jira--view-fetch buf key)))

(defun jira-view-refresh ()
  "Reload the issue shown in this buffer."
  (interactive)
  (jira--view-fetch (current-buffer) jira-view--key))

;;;; Editing issues

(defun jira--edit (key fields)
  "Run `jira issue edit KEY' with FIELDS (flag/value strings)."
  (jira--run-and-refresh key
                         (append (list "issue" "edit" key) fields
                                 (list "--no-input"))
                         "jira: %s updated" key))

(defun jira--description-from-raw (text)
  "Extract a plain-text description from the raw JSON TEXT, or nil.
Returns nil when the description is structured (Atlassian Document Format)."
  (let ((d (alist-get 'description
                      (alist-get 'fields (jira--parse-json text)))))
    (and (stringp d) d)))

;;;###autoload
(defun jira-edit-description (&optional key)
  "Edit the description of issue KEY in a buffer and send it with C-c C-c.
The new text replaces the whole description."
  (interactive)
  (let ((key (or key (jira--read-key))))
    (message "jira: fetching %s..." key)
    (jira--run
     (list "issue" "view" key "--raw")
     (lambda (raw)
       (let ((initial (and jira-prefill-description
                           (jira--description-from-raw raw))))
         (jira--compose
          (format "description of %s" key) initial
          (lambda (body)
            (when (or initial
                      (y-or-n-p (format "Replace the whole description of %s? "
                                        key)))
              (jira--edit key (list "-b" body))))))))))

;;;###autoload
(defun jira-edit-summary (&optional key)
  "Edit the title of issue KEY."
  (interactive)
  (let* ((key (or key (jira--read-key)))
         (entry (and (derived-mode-p 'jira-list-mode)
                     (tabulated-list-get-entry)))
         (summary (jira--read-nonempty (format "Summary of %s: " key) "summary"
                                       (and entry (aref entry 1)))))
    (jira--edit key (list "-s" summary))))

;;;###autoload
(defun jira-comment (&optional key)
  "Write a comment on issue KEY in a buffer and send it with C-c C-c."
  (interactive)
  (let ((key (or key (jira--read-key))))
    (jira--compose
     (format "comment on %s" key) nil
     (lambda (body)
       (jira--run-and-refresh key (list "issue" "comment" "add" key body)
                              "jira: comment added to %s" key)))))

;;;###autoload
(defun jira-move (&optional key)
  "Change the status of issue KEY."
  (interactive)
  (let* ((key (or key (jira--read-key)))
         (state (string-trim
                 (completing-read (format "Move %s to: " key) jira-states))))
    (when (string-empty-p state)
      (user-error "Empty status"))
    (jira--run-and-refresh key (list "issue" "move" key state)
                           "jira: %s moved to %s" key state)))

;;;###autoload
(defun jira-assign (&optional key)
  "Assign issue KEY.  Enter an e-mail or display name, or x for nobody."
  (interactive)
  (let* ((key (or key (jira--read-key)))
         (login (jira--login))
         (user (string-trim
                (read-string
                 (format "Assignee of %s (e-mail or name, x = nobody%s): "
                         key (if login (concat ", default " login) ""))
                 nil nil login))))
    (when (string-empty-p user)
      (user-error "Empty assignee"))
    (jira--run-and-refresh key (list "issue" "assign" key user)
                           "jira: %s assigned to %s" key user)))

;;;###autoload
(defun jira-copy-key ()
  "Copy the issue key in the current context to the kill ring."
  (interactive)
  (let ((key (jira--read-key)))
    (kill-new key)
    (message "Copied %s" key)))

;;;;; Dates

(defun jira--set-date (key label field variable)
  "Set date FIELD of issue KEY, called LABEL.  VARIABLE names its option."
  (unless field
    (user-error "Set `%s' first" variable))
  (require 'org)
  (let* ((key (or key (jira--read-key)))
         (config (jira--project-config (jira--project-of key)))
         (config (if (file-readable-p config) config (jira--config-path))))
    (unless (file-readable-p config)
      (user-error "Cannot read %s" config))
    (let* ((field-key (jira--field-key config field))
           (date (org-read-date nil nil nil (format "%s of %s: " label key)))
           ;; `jira--run' passes this file to jira-cli with --config.
           (jira-config-file (jira--date-config config field-key)))
      (jira--edit key (list "--custom" (concat "jira-el-date=" date))))))

;;;###autoload
(defun jira-set-due-date (&optional key)
  "Set the due date of issue KEY, picked from the calendar."
  (interactive)
  (jira--set-date key "Due date" "duedate" nil))

;;;###autoload
(defun jira-set-start-date (&optional key)
  "Set the start date of issue KEY, picked from the calendar."
  (interactive)
  (jira--set-date key "Start date" jira-start-date-field 'jira-start-date-field))

;;;###autoload
(defun jira-set-end-date (&optional key)
  "Set the end date of issue KEY, picked from the calendar."
  (interactive)
  (jira--set-date key "End date" jira-end-date-field 'jira-end-date-field))

;;;; Creating issues

;;;###autoload
(defun jira-create ()
  "Create an issue: ask for type and summary, then write the description."
  (interactive)
  (let ((type (completing-read "Issue type: " jira-issue-types))
        (summary (jira--read-nonempty "Summary: " "summary")))
    (jira--compose
     (format "description of new %s" type) nil
     (lambda (body)
       (jira--run (list "issue" "create" "-t" type "-s" summary
                        "-b" body "--no-input")
                  (lambda (text)
                    (message "jira: %s" (jira--last-line text))
                    (jira--refresh-list))))
     t)))

;;;###autoload
(defun jira-create-subtask (&optional parent)
  "Create a sub-task of issue PARENT: ask for a summary and a description.
PARENT is the issue of the list line or view buffer, or is asked for."
  (interactive)
  (let* ((parent (or parent (jira--read-key)))
         (summary (jira--read-nonempty
                   (format "Sub-task of %s, summary: " parent) "summary")))
    (jira--compose
     (format "description of new sub-task of %s" parent) nil
     (lambda (body)
       (let* ((project (jira--project-of parent))
              (config (jira--project-config project))
              (found (file-readable-p config))
              (type (or (and found (jira--config-subtask-type config))
                        jira-subtask-type))
              ;; `jira--run' passes this file to jira-cli with --config.
              (jira-config-file (if found config jira-config-file)))
         (jira--run
          (append (list "issue" "create"
                        "-t" type
                        "-P" parent
                        "-s" summary
                        "-p" project
                        "--no-input")
                  (unless (string-empty-p body) (list "-b" body)))
          (lambda (text)
            (message "jira: %s" (jira--last-line text))
            (jira--refresh-views parent)))))
     t)))

;;;; Worklog

(defun jira--valid-duration-p (s)
  "Return non-nil if S looks like a Jira duration such as \"2h 30m\"."
  (string-match-p
   "\\`[0-9]+\\(?:\\.[0-9]+\\)?[wdhm]\\(?: +[0-9]+\\(?:\\.[0-9]+\\)?[wdhm]\\)*\\'"
   s))

(defun jira--read-duration (prompt)
  "Read a Jira duration with PROMPT, e.g. \"2h 30m\" or \"1d\"."
  (let ((s (string-trim (read-string prompt))))
    (unless (jira--valid-duration-p s)
      (user-error "Use units w, d, h, m, e.g. \"2h 30m\" (got \"%s\")" s))
    s))

(defun jira--read-estimate ()
  "Read an optional new remaining estimate; return nil when left empty."
  (let ((e (string-trim
            (read-string "New remaining estimate (empty = unchanged): "))))
    (cond ((string-empty-p e) nil)
          ((jira--valid-duration-p e) e)
          (t (user-error "Bad estimate \"%s\"" e)))))

(defun jira--read-started ()
  "Read a local start time and return it in UTC as \"YYYY-MM-DD HH:MM:00\".
jira-cli takes a time without zone information as UTC, so the conversion is
done here, using the time zone of Emacs."
  (let* ((default (format-time-string "%Y-%m-%d %H:%M"))
         (s (string-trim (read-string "Started (YYYY-MM-DD HH:MM): " default)))
         (p (parse-time-string s)))
    (unless (and (nth 1 p) (nth 2 p) (nth 3 p) (nth 4 p) (nth 5 p))
      (user-error "Use the form YYYY-MM-DD HH:MM"))
    (format-time-string
     "%Y-%m-%d %H:%M:00"
     (encode-time (list 0 (nth 1 p) (nth 2 p) (nth 3 p) (nth 4 p) (nth 5 p)
                        nil -1 nil))
     t)))

;;;###autoload
(defun jira-worklog (&optional key advanced)
  "Log work time on issue KEY.
Asks for the time spent (e.g. \"2h 30m\") and an optional comment.
Asks for the start time (default now, local time zone) when
`jira-worklog-ask-started' is non-nil.  With prefix argument ADVANCED also
ask for the start time and the new remaining estimate."
  (interactive (list nil current-prefix-arg))
  (let* ((key (or key (jira--read-key)))
         (spent (jira--read-duration
                 (format "Time spent on %s (e.g. 2h 30m): " key)))
         (comment (string-trim (read-string "Comment (optional): ")))
         (started (and (or advanced jira-worklog-ask-started)
                       (jira--read-started)))
         (estimate (and advanced (jira--read-estimate))))
    (jira--run-and-refresh
     key
     (append (list "issue" "worklog" "add" key spent "--no-input")
             (unless (string-empty-p comment) (list "--comment" comment))
             (when started (list "--started" started "--timezone" "UTC"))
             (when estimate (list "--new-estimate" estimate)))
     "jira: logged %s on %s" spent key)))

;;;; Initialisation

(defun jira--init-args (project force)
  "Return the `jira init' arguments for PROJECT, with --force when FORCE."
  (append (list "init"
                "--installation" jira-installation
                "--server" (jira--server)
                "--login" (jira--login)
                "--auth-type" jira-auth-type
                "--project" project
                ;; A board belongs to one project.  "None" stops jira-cli
                ;; from asking for one.
                "--board" (or (and (equal project (jira--main-project))
                                   jira-board)
                              "None"))
          (when force (list "--force"))))

;;;###autoload
(defun jira-init ()
  "Create the jira-cli configs without asking questions.
Runs `jira init' once for `jira-project' and each of `jira-projects', with
--installation, --server, --login, --auth-type and --project taken from the
user options or `auth-sources'.  See `jira--project-config' for the file
names."
  (interactive)
  (unless (jira--main-project)
    (user-error "Set `jira-project' or `jira-projects' first"))
  (unless (and (jira--server) (jira--login) (jira--token))
    (user-error "No Jira login for %s in `auth-sources' %S"
                (or jira-server "*.atlassian.net") auth-sources))
  (let* ((projects (delete-dups (cons (jira--main-project)
                                      (copy-sequence jira-projects))))
         ;; Work out every file name before `jira-config-file' is rebound.
         (targets (mapcar (lambda (p) (cons p (jira--project-config p)))
                          projects))
         (existing (seq-filter #'file-exists-p (mapcar #'cdr targets))))
    (when (and existing
               (not (y-or-n-p (format "Overwrite %s? "
                                      (string-join existing ", ")))))
      (user-error "Aborted"))
    (pcase-dolist (`(,project . ,file) targets)
      ;; `jira--run' passes this file to jira-cli with --config.
      (let ((jira-config-file file))
        (jira--run (jira--init-args project (file-exists-p file))
                   (lambda (text)
                     (message "jira init %s: done%s" project
                              (jira--output-note text))))))))

;;;; Menu

;;;###autoload (autoload 'jira-menu "jira" nil t)
(transient-define-prefix jira-menu ()
  "Browse and edit Jira issues.
The keys are those of `jira-command-map'."
  [["Browse"
    ("l" "My issues" jira-list)
    ("v" "View issue" jira-view)
    ("E" "Epics" jira-epics)
    ("C" "Issues of an epic" jira-epic-issues)
    ("p" "Switch project" jira-switch-project)]
   ["Edit issue"
    ("m" "Change status" jira-move)
    ("c" "Comment" jira-comment)
    ("t" "Log time" jira-worklog)
    ("a" "Assign" jira-assign)
    ("s" "Summary" jira-edit-summary)
    ("e" "Description" jira-edit-description)]
   ["Dates"
    ("d" "Due" jira-set-due-date)
    ("b" "Start" jira-set-start-date)
    ("f" "End" jira-set-end-date)]
   ["Other"
    ("n" "New issue" jira-create)
    ("N" "New sub-task" jira-create-subtask)
    ("w" "Copy key" jira-copy-key)
    ("i" "Set up jira-cli" jira-init)]])

(provide 'jira)
;;; jira.el ends here
