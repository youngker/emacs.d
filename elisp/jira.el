;;; jira.el --- Browse and edit Jira issues with ankitpokhrel/jira-cli  -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "27.1"))
;; Keywords: tools, convenience

;;; Commentary:

;; jira.el is a thin Emacs frontend for jira-cli
;; (https://github.com/ankitpokhrel/jira-cli).
;;
;; Setup
;; -----
;; 1. Install jira-cli (go install github.com/ankitpokhrel/jira-cli/cmd/jira@latest).
;; 2. Put the API token in ~/.authinfo(.gpg):
;;
;;      machine your-org.atlassian.net login you@example.com password API_TOKEN
;;
;; 3. In init.el:
;;
;;      (use-package jira
;;        :ensure nil
;;        :load-path "~/.emacs.d/packages/"
;;        :bind-keymap ("C-c j" . jira-command-map)
;;        :custom
;;        (jira-server "https://your-org.atlassian.net")  ; no /wiki here
;;        (jira-login "you@example.com")
;;        (jira-project "PROJ")
;;        (jira-authinfo-host "your-org.atlassian.net"))
;;
;; 4. Run M-x jira-init once.  It runs `jira init' non-interactively and
;;    writes the jira-cli config file (server, login, project).
;;
;; The token is passed to jira-cli through the JIRA_API_TOKEN environment
;; variable (never on the command line).  `jira-token' can be set instead of
;; using authinfo.  jira-cli has no flag for server/login/token on normal
;; commands, which is why the config file from `jira-init' is needed.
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

(defgroup jira nil
  "Emacs frontend for jira-cli."
  :group 'tools
  :prefix "jira-")

(defcustom jira-executable "jira"
  "Name or path of the jira-cli executable."
  :type 'string)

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

(defcustom jira-server nil
  "Jira server URL for `jira-init', e.g. \"https://org.atlassian.net\".
This is the Jira URL itself: no /wiki suffix (that is Confluence)."
  :type '(choice (const nil) string))

(defcustom jira-login nil
  "Jira login (e-mail on Cloud) for `jira-init'."
  :type '(choice (const nil) string))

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
  "Jira API token: a string or a function returning one.
When nil, the token is looked up in authinfo (see `jira-authinfo-host')."
  :type '(choice (const nil) string function))

(defcustom jira-authinfo-host nil
  "The `machine' value to look up in authinfo for the API token."
  :type '(choice (const nil) string))

(defcustom jira-auth-type "basic"
  "Value of JIRA_AUTH_TYPE: `basic' (Cloud API token), `bearer' (PAT) ..."
  :type 'string)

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

(defcustom jira-view-comments 10
  "Number of comments shown by `jira-view'.  0 shows none."
  :type 'integer)

(defcustom jira-prefill-description t
  "If non-nil, `jira-edit-description' pre-fills the current description.
This only works when jira-cli returns the description as plain text.  When it
cannot, the buffer starts empty and the whole description gets replaced."
  :type 'boolean)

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

(defconst jira--key-regexp "\\`[A-Z][A-Z0-9_]*-[0-9]+\\'")

(defvar-local jira-list--jql nil)
(defvar-local jira-view--key nil)
(defvar-local jira-list--scope nil)
(defvar-local jira-list--epic nil)
(defvar-local jira-list--entries nil)
(defvar-local jira-list--group nil)
(defvar-local jira-list--next nil)
(defvar jira--jql-history nil)
(defvar jira--scope nil
  "Current list scope: a project key, \"ALL\", or nil for the default.")

(defun jira--scope ()
  "Return the effective list scope: a project key or \"ALL\"."
  (or jira--scope
      (if jira-projects "ALL" jira-project)))

;;;; Running jira-cli

(defun jira--secret (s)
  "Return secret S, calling it when it is a function."
  (if (functionp s) (funcall s) s))

(defun jira--token ()
  "Return the API token, or nil."
  (or (jira--secret jira-token)
      (when jira-authinfo-host
        (let ((e (car (auth-source-search :host jira-authinfo-host
                                          :max 1 :require '(:secret)))))
          (and e (jira--secret (plist-get e :secret)))))))

(defun jira--last-line (text)
  "Return the last non-empty line of TEXT."
  (or (car (last (split-string (string-trim text) "\n" t))) ""))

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

(defun jira--run (args callback)
  "Run jira-cli with ARGS asynchronously.
On success CALLBACK is called with the output string.  On failure the error
is shown in the *jira-error* buffer."
  (unless (executable-find jira-executable)
    (user-error "Cannot find executable `%s' (set `jira-executable')"
                jira-executable))
  (let* ((token (jira--token))
         (process-environment
          (append (when token
                    (list (concat "JIRA_API_TOKEN=" token)
                          (concat "JIRA_AUTH_TYPE=" jira-auth-type)))
                  (list "NO_COLOR=1")
                  process-environment))
         (cmd (append (list jira-executable)
                      (when jira-config-file
                        (list "--config" (expand-file-name jira-config-file)))
                      args))
         (out (generate-new-buffer " *jira-out*")))
    (let ((proc
           (make-process
            :name "jira"
            :buffer out
            :command cmd
            :connection-type 'pipe
            :noquery t
            :sentinel
            (lambda (proc _event)
              (when (memq (process-status proc) '(exit signal))
                (let* ((code (process-exit-status proc))
                       (ok (and (eq (process-status proc) 'exit)
                                (zerop code)))
                       (text (ansi-color-filter-apply
                              (with-current-buffer out (buffer-string)))))
                  (kill-buffer out)
                  (if ok
                      (funcall callback text)
                    (jira--report-error args text code))))))))
      ;; No command here reads stdin; if jira-cli prompts anyway it gets EOF
      ;; and fails with a message instead of hanging.
      (process-send-eof proc))))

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
  (cond
   ((and (derived-mode-p 'jira-list-mode) (tabulated-list-get-id)))
   (jira-view--key)))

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

(defvar-local jira-compose--submit nil)

(defvar jira-compose-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'jira-compose-submit)
    (define-key map (kbd "C-c C-k") #'jira-compose-cancel)
    map))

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
  (let ((text (string-trim-right (buffer-string)))
        (fn (car jira-compose--submit))
        (allow-empty (cdr jira-compose--submit)))
    (when (and (not allow-empty) (string-empty-p (string-trim text)))
      (user-error "Empty text"))
    (quit-window t)
    (funcall fn text)))

(defun jira-compose-cancel ()
  "Discard this buffer."
  (interactive)
  (quit-window t)
  (message "jira: cancelled"))

;;;; List

(defvar jira-list-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "RET") #'jira-view)
    (define-key map (kbd "g") #'jira-list-refresh)
    (define-key map (kbd "/") #'jira-list-search)
    (define-key map (kbd "P") #'jira-switch-project)
    (define-key map (kbd "G") #'jira-list-toggle-group)
    (define-key map (kbd "E") #'jira-epic-issues)
    (define-key map (kbd "M") #'jira-list-more)
    (define-key map (kbd "c") #'jira-comment)
    (define-key map (kbd "e") #'jira-edit-description)
    (define-key map (kbd "s") #'jira-edit-summary)
    (define-key map (kbd "m") #'jira-move)
    (define-key map (kbd "t") #'jira-worklog)
    (define-key map (kbd "+") #'jira-create)
    (define-key map (kbd "N") #'jira-create-subtask)
    (define-key map (kbd "d") #'jira-set-due-date)
    (define-key map (kbd "a") #'jira-assign)
    (define-key map (kbd "b") #'jira-set-start-date)
    (define-key map (kbd "f") #'jira-set-end-date)
    (define-key map (kbd "w") #'jira-copy-key)
    map))

(define-derived-mode jira-list-mode tabulated-list-mode "Jira-List"
  "Major mode listing Jira issues.
\\{jira-list-mode-map}"
  (setq tabulated-list-format
        [("Key" 12 jira--key<) ("Summary" 64 t) ("Status" 14 t) ("Assignee" 18 t)])
  (setq tabulated-list-padding 1)
  (tabulated-list-init-header))

(defun jira--clean-cell (s)
  "Return S as a single line of text for a list column."
  (string-trim (replace-regexp-in-string "[\t\r\n]+" " " (or s ""))))

(defun jira--parse-list (text)
  "Parse the --raw JSON TEXT of an issue list into list entries, or nil."
  (let ((obj (jira--parse-json text)))
    (condition-case nil
        (let (entries)
          (dolist (issue (or (alist-get 'issues obj) obj))
            (let ((key (alist-get 'key issue))
                  (f (alist-get 'fields issue)))
              (when (and (stringp key) (string-match-p jira--key-regexp key))
                (push (list key
                            (vector key
                                    (jira--clean-cell (alist-get 'summary f))
                                    (jira--clean-cell
                                     (alist-get 'name (alist-get 'status f)))
                                    (jira--clean-cell
                                     (alist-get 'displayName
                                                (alist-get 'assignee f)))))
                      entries))))
          (nreverse entries))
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

(defun jira--list-args (jql &optional scope from)
  "Return the `jira issue list' arguments for JQL within SCOPE.
SCOPE is a project key, or \"ALL\" for every project in `jira-projects'
\(done with a project clause in the JQL and no -p, as jira-cli does for
`-q\"project IS NOT EMPTY\"')."
  (let* ((scope (or scope (jira--scope)))
         (all (and (equal scope "ALL") jira-projects t))
         (project (cond (all nil)
                        ((equal scope "ALL") jira-project)
                        (t scope)))
         (parts (jira--split-order-by jql))
         (where (string-trim (or (nth 0 parts) "")))
         (field (or (nth 1 parts) jira-order-by))
         (dir (nth 2 parts))
         (clause (when all
                   (format "project in (%s)"
                           (mapconcat #'identity jira-projects ", ")))))
    (when clause
      (setq where (if (string-empty-p where)
                      clause
                    (concat clause " AND (" where ")"))))
    (append (list "issue" "list" "--raw")
            (list "--paginate" (format "%d:%d" (or from 0) jira-list-page-size))
            (when project
              (list "-p" project))
            (when field
              (list "--order-by" field))
            (when (equal dir "ASC")
              (list "--reverse"))
            (unless (string-empty-p where)
              (list "-q" where)))))

(defun jira--project-of (key)
  "Return the project part of issue KEY."
  (car (split-string key "-")))

(defun jira--key-number (key)
  "Return the numeric part of issue KEY."
  (if (string-match "-\\([0-9]+\\)\\'" key)
      (string-to-number (match-string 1 key))
    0))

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

(defun jira--epic-args (epic from)
  "Return the `jira epic list' arguments for the issues of EPIC at offset FROM."
  (append (list "epic" "list" epic "--raw")
          (list "--paginate" (format "%d:%d" (or from 0) jira-list-page-size)
                "-p" (jira--project-of epic))))

(defun jira--fetch-args (buf jql from)
  "Return the jira-cli arguments that fill list buffer BUF."
  (let ((epic (buffer-local-value 'jira-list--epic buf)))
    (if epic
        (jira--epic-args epic from)
      (jira--list-args jql (buffer-local-value 'jira-list--scope buf) from))))

(defun jira--list-fetch (buf jql &optional from)
  "Fill list buffer BUF with the issues matching JQL, starting at offset FROM.
With a non-zero FROM the issues are appended to those already shown."
  (message "jira: loading issues...")
  (jira--run
   (jira--fetch-args buf jql from)
   (lambda (text)
     (when (buffer-live-p buf)
       (with-current-buffer buf
         (let ((new (jira--parse-list text)))
           (setq jira-list--entries
                 (if (and from (> from 0)) (append jira-list--entries new) new))
           (setq jira-list--next
                 (when (>= (length new) jira-list-page-size)
                   (+ (or from 0) jira-list-page-size)))
           (setq tabulated-list-entries (jira--arrange jira-list--entries))
           (tabulated-list-print t)
           (if new
               (message "jira: %d issues%s" (length jira-list--entries)
                        (if jira-list--next " (more available: press M)" ""))
             (message "jira: no issues parsed%s"
                      (if (string-blank-p text) ""
                        (concat " (output: " (jira--last-line text) ")"))))))))))

(defun jira--open-list (jql &optional name epic)
  "Open an issue list buffer NAME (default *jira-list*) for JQL.
With EPIC, an issue key, list the issues of that epic instead."
  (let ((buf (get-buffer-create (or name "*jira-list*")))
        (scope (jira--scope)))
    (with-current-buffer buf
      (jira-list-mode)
      (setq jira-list--jql jql
            jira-list--scope scope
            jira-list--epic epic
            jira-list--group (and (not epic) jira-list-group-by-project)))
    (pop-to-buffer-same-window buf)
    (jira--list-fetch buf jql)))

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
  (let* ((choices (append (when jira-projects '("ALL")) jira-projects
                          (and (not (member jira-project jira-projects))
                               jira-project (list jira-project))))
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
  (setq tabulated-list-entries (jira--arrange jira-list--entries))
  (tabulated-list-print t)
  (message "jira: grouping by project %s" (if jira-list--group "on" "off")))

(defun jira-list-refresh ()
  "Reload the issue list."
  (interactive)
  (jira--list-fetch (current-buffer) jira-list--jql))

;;;; View

(defvar jira-view-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "g") #'jira-view-refresh)
    (define-key map (kbd "c") #'jira-comment)
    (define-key map (kbd "e") #'jira-edit-description)
    (define-key map (kbd "s") #'jira-edit-summary)
    (define-key map (kbd "m") #'jira-move)
    (define-key map (kbd "t") #'jira-worklog)
    (define-key map (kbd "E") #'jira-epic-issues)
    (define-key map (kbd "N") #'jira-create-subtask)
    (define-key map (kbd "d") #'jira-set-due-date)
    (define-key map (kbd "a") #'jira-assign)
    (define-key map (kbd "b") #'jira-set-start-date)
    (define-key map (kbd "f") #'jira-set-end-date)
    (define-key map (kbd "w") #'jira-copy-key)
    map))

(define-derived-mode jira-view-mode special-mode "Jira-View"
  "Major mode showing one Jira issue.
\\{jira-view-mode-map}")

(defcustom jira-view-show-worklog t
  "If non-nil, `jira-view' appends time tracking and worklog entries.
They are read from the raw JSON of the issue, which costs one extra
jira-cli call per view.  Jira only embeds the first 20 worklogs in an issue."
  :type 'boolean)

(defun jira--parse-json (text)
  "Parse JSON TEXT into alists and lists, or return nil."
  (when (fboundp 'json-parse-string)
    (condition-case nil
        (json-parse-string text :object-type 'alist :array-type 'list
                           :null-object nil :false-object nil)
      (error nil))))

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
            (mapconcat
             (lambda (w)
               (let ((c (string-trim (jira--adf-text (alist-get 'comment w)))))
                 (format "%s  %-8s %s%s"
                         (jira--short-time (alist-get 'started w))
                         (or (alist-get 'timeSpent w) "")
                         (or (alist-get 'displayName (alist-get 'author w)) "")
                         (if (string-empty-p c) "" (concat "  - " c)))))
             logs "\n")
            "\n"
            (if (and (numberp total) (> total (length logs)))
                (format "(showing %d of %d worklogs)\n" (length logs) total)
              ""))
         "No worklogs.\n")))))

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

(defun jira--view-buffer-name (key)
  "Return the view buffer name for KEY."
  (format "*jira-issue: %s*" key))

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
    (while (string-match "\u2022\\|\\_<[A-Z][A-Z0-9_]*-[0-9]+ " text pos)
      (let ((beg (match-beginning 0)))
        (setq pos (match-end 0))
        (when (and (/= (aref text beg) ?\u2022)
                   (>= (seq-count (lambda (c) (= c ?\u2022))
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

(defun jira--refresh-views (key)
  "Refresh the view buffer of KEY and the issue list, if they exist."
  (let ((v (get-buffer (jira--view-buffer-name key)))
        (l (get-buffer "*jira-list*")))
    (when (buffer-live-p v)
      (jira--view-fetch v key))
    (when (buffer-live-p l)
      (with-current-buffer l
        (jira--list-fetch l jira-list--jql)))))

;;;; Editing

(defun jira--edit (key fields)
  "Run `jira issue edit KEY' with FIELDS (flag/value strings)."
  (jira--run (append (list "issue" "edit" key) fields (list "--no-input"))
             (lambda (_text)
               (message "jira: %s updated" key)
               (jira--refresh-views key))))

(defun jira--description-from-raw (text)
  "Extract a plain-text description from the raw JSON TEXT, or nil.
Returns nil when the description is structured (Atlassian Document Format)."
  (when (fboundp 'json-parse-string)
    (condition-case nil
        (let* ((obj (json-parse-string text :object-type 'alist
                                       :null-object nil :false-object nil))
               (d (alist-get 'description (alist-get 'fields obj))))
          (and (stringp d) d))
      (error nil))))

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
       (let* ((initial (and jira-prefill-description
                            (jira--description-from-raw raw)))
              (prefilled (and initial t)))
         (jira--compose
          (format "description of %s" key) initial
          (lambda (body)
            (when (or prefilled
                      (y-or-n-p (format "Replace the whole description of %s? "
                                        key)))
              (jira--edit key (list "-b" body))))))))))

;;;###autoload
(defun jira-edit-summary (&optional key)
  "Edit the title of issue KEY."
  (interactive)
  (let* ((key (or key (jira--read-key)))
         (initial (and (derived-mode-p 'jira-list-mode)
                       (tabulated-list-get-entry)
                       (aref (tabulated-list-get-entry) 1)))
         (summary (string-trim (read-string (format "Summary of %s: " key)
                                            initial))))
    (when (string-empty-p summary)
      (user-error "Empty summary"))
    (jira--edit key (list "-s" summary))))

;;;###autoload
(defun jira-comment (&optional key)
  "Write a comment on issue KEY in a buffer and send it with C-c C-c."
  (interactive)
  (let ((key (or key (jira--read-key))))
    (jira--compose
     (format "comment on %s" key) nil
     (lambda (body)
       (jira--run (list "issue" "comment" "add" key body)
                  (lambda (_text)
                    (message "jira: comment added to %s" key)
                    (jira--refresh-views key)))))))

;;;###autoload
(defun jira-move (&optional key)
  "Change the status of issue KEY."
  (interactive)
  (let* ((key (or key (jira--read-key)))
         (state (string-trim
                 (completing-read (format "Move %s to: " key) jira-states))))
    (when (string-empty-p state)
      (user-error "Empty status"))
    (jira--run (list "issue" "move" key state)
               (lambda (_text)
                 (message "jira: %s moved to %s" key state)
                 (jira--refresh-views key)))))

;;;###autoload
(defun jira-create ()
  "Create an issue: ask for type and summary, then write the description."
  (interactive)
  (let ((type (completing-read "Issue type: " jira-issue-types))
        (summary (string-trim (read-string "Summary: "))))
    (when (string-empty-p summary)
      (user-error "Empty summary"))
    (jira--compose
     (format "description of new %s" type) nil
     (lambda (body)
       (jira--run (list "issue" "create" "-t" type "-s" summary
                        "-b" body "--no-input")
                  (lambda (text)
                    (message "jira: %s" (jira--last-line text))
                    (let ((l (get-buffer "*jira-list*")))
                      (when (buffer-live-p l)
                        (with-current-buffer l
                          (jira--list-fetch l jira-list--jql)))))))
     t)))

;;;###autoload
;;;; Per-project config files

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
                (beg (point))
                found)
            (forward-line 1)
            (while (and (not (eobp))
                        (or (looking-at-p " *- ")
                            (> (current-indentation) indent)))
              (forward-line 1))
            (dolist (entry (split-string (buffer-substring beg (point))
                                         "^ *- " t))
              (when (and (not found)
                         (equal (jira--yaml-value "subtask" entry) "true"))
                (setq found (or (jira--yaml-value "handle" entry)
                                (jira--yaml-value "name" entry)))))
            found))))))

;;;; Assignee and dates

(declare-function org-read-date "org")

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
            (when (and key name (string-equal-ignore-case name field))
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
           (jira-config-file (jira--date-config config field-key)))
      (jira--edit key (list "--custom" (concat "jira-el-date=" date))))))

(defun jira-set-due-date (&optional key)
  "Set the due date of issue KEY, picked from the calendar."
  (interactive)
  (jira--set-date key "Due date" "duedate" nil))

(defun jira-set-start-date (&optional key)
  "Set the start date of issue KEY, picked from the calendar."
  (interactive)
  (jira--set-date key "Start date" jira-start-date-field 'jira-start-date-field))

(defun jira-set-end-date (&optional key)
  "Set the end date of issue KEY, picked from the calendar."
  (interactive)
  (jira--set-date key "End date" jira-end-date-field 'jira-end-date-field))

(defun jira-assign (&optional key)
  "Assign issue KEY.  Enter an e-mail or display name, or x for nobody."
  (interactive)
  (let* ((key (or key (jira--read-key)))
         (user (string-trim
                (read-string
                 (format "Assignee of %s (e-mail or name, x = nobody%s): "
                         key (if jira-login (concat ", default " jira-login) ""))
                 nil nil jira-login))))
    (when (string-empty-p user)
      (user-error "Empty assignee"))
    (jira--run (list "issue" "assign" key user)
               (lambda (_text)
                 (message "jira: %s assigned to %s" key user)
                 (jira--refresh-views key)))))

(defun jira-create-subtask (&optional parent)
  "Create a sub-task of issue PARENT: ask for a summary and a description.
PARENT is the issue of the list line or view buffer, or is asked for."
  (interactive)
  (let* ((parent (or parent (jira--read-key)))
         (summary (string-trim
                   (read-string (format "Sub-task of %s, summary: " parent)))))
    (when (string-empty-p summary)
      (user-error "Empty summary"))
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

(defun jira-copy-key ()
  "Copy the issue key in the current context to the kill ring."
  (interactive)
  (let ((key (jira--read-key)))
    (kill-new key)
    (message "Copied %s" key)))

(defcustom jira-worklog-ask-started t
  "If non-nil, `jira-worklog' always asks for the start time.
The default answer is the current time, so RET alone logs work as of now.
When nil, the start time is only asked with a prefix argument."
  :type 'boolean)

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
         (spent (jira--read-duration (format "Time spent on %s (e.g. 2h 30m): " key)))
         (comment (string-trim (read-string "Comment (optional): ")))
         (started (and (or advanced jira-worklog-ask-started)
                       (jira--read-started)))
         (estimate (and advanced
                        (let ((e (string-trim
                                  (read-string
                                   "New remaining estimate (empty = unchanged): "))))
                          (unless (string-empty-p e)
                            (if (jira--valid-duration-p e) e
                              (user-error "Bad estimate \"%s\"" e)))))))
    (jira--run
     (append (list "issue" "worklog" "add" key spent "--no-input")
             (unless (string-empty-p comment) (list "--comment" comment))
             (when started (list "--started" started "--timezone" "UTC"))
             (when estimate (list "--new-estimate" estimate)))
     (lambda (_text)
       (message "jira: logged %s on %s" spent key)
       (jira--refresh-views key)))))

;;;; Initialisation

(defun jira--config-path ()
  "Return the jira-cli config file that is in effect."
  (expand-file-name
   (or jira-config-file
       (getenv "JIRA_CONFIG_FILE")
       "~/.config/.jira/.config.yml")))

;;;###autoload
(defun jira-init ()
  "Create the jira-cli configs non-interactively from `jira-server' etc.
Runs `jira init' once for `jira-project' and each of `jira-projects', with
--installation, --server, --login, --auth-type and --project taken from the
user options.  See `jira--project-config' for the file names.  The API
token must be available (authinfo or `jira-token')."
  (interactive)
  (unless jira-server (user-error "Set `jira-server' first"))
  (unless jira-login (user-error "Set `jira-login' first"))
  (unless (jira--main-project)
    (user-error "Set `jira-project' or `jira-projects' first"))
  (unless (jira--token)
    (user-error "No API token found: set `jira-token' or `jira-authinfo-host'"))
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
    (dolist (target targets)
      (let ((project (car target))
            (jira-config-file (cdr target)))
        (jira--run
         (append (list "init"
                       "--installation" jira-installation
                       "--server" (string-remove-suffix "/" jira-server)
                       "--login" jira-login
                       "--auth-type" jira-auth-type
                       "--project" project
                       ;; A board belongs to one project.  "None" stops
                       ;; jira-cli from asking for one.
                       "--board" (or (and (equal project (jira--main-project))
                                          jira-board)
                                     "None"))
                 (when (file-exists-p (cdr target)) (list "--force")))
         (lambda (text)
           (message "jira init %s: done%s" project
                    (if (string-blank-p text) ""
                      (concat " (" (jira--last-line text) ")")))))))))

;;;; Key map

(defvar jira-command-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "l") #'jira-list)
    (define-key map (kbd "p") #'jira-switch-project)
    (define-key map (kbd "v") #'jira-view)
    (define-key map (kbd "e") #'jira-edit-description)
    (define-key map (kbd "s") #'jira-edit-summary)
    (define-key map (kbd "c") #'jira-comment)
    (define-key map (kbd "m") #'jira-move)
    (define-key map (kbd "t") #'jira-worklog)
    (define-key map (kbd "E") #'jira-epics)
    (define-key map (kbd "C") #'jira-epic-issues)
    (define-key map (kbd "n") #'jira-create)
    (define-key map (kbd "N") #'jira-create-subtask)
    (define-key map (kbd "d") #'jira-set-due-date)
    (define-key map (kbd "a") #'jira-assign)
    (define-key map (kbd "b") #'jira-set-start-date)
    (define-key map (kbd "f") #'jira-set-end-date)
    (define-key map (kbd "w") #'jira-copy-key)
    (define-key map (kbd "i") #'jira-init)
    map)
  "Keymap for jira commands.  Bind it, e.g. to `C-c j'.")

(provide 'jira)
;;; jira.el ends here
