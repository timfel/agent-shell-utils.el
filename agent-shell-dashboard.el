;;; agent-shell-dashboard.el --- Worktree control center for agent-shell -*- lexical-binding: t -*-

;; Copyright (C) 2026 Tim Felgentreff

;; Author: Tim Felgentreff
;; URL: https://github.com/timfel/agent-shell-utils
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (agent-shell "0.58.1"))
;; Keywords: tools, convenience

;; This file is not part of GNU Emacs.

;;; Commentary:

;; A tabulated list of agent-shell worktree folders: visit, resume, rename
;; or delete them.  Local state only, no external services.

;;; Code:

(require 'agent-shell)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)

(declare-function agent-shell-buffers "agent-shell" ())
(declare-function agent-shell-cwd "agent-shell-project" ())
(declare-function agent-shell-rename-buffer "agent-shell" ())
(declare-function agent-shell-select-config "agent-shell" (&key prompt))
(declare-function agent-shell-status "agent-shell" (&key shell-buffer))
(declare-function agent-shell--resolve-preferred-config "agent-shell" ())
(declare-function agent-shell--start "agent-shell" (&rest args))

(defgroup agent-shell-dashboard nil
  "Dashboard for agent-shell worktree folders."
  :group 'agent-shell)

(defcustom agent-shell-dashboard-worktree-search-directories
  (list user-emacs-directory)
  "Directories searched by `agent-shell-dashboard'.

Each directory is checked for its own `.agent-shell/transcripts' and
`.agent-shell/worktrees' directories, and for one level of child
directories containing those folders."
  :type '(repeat directory)
  :group 'agent-shell-dashboard)

(defconst agent-shell-dashboard--buffer-name "*agent-shell dashboard*")

(defconst agent-shell-dashboard--folder-column-width 72)

(defvar agent-shell-cwd-function)
(defvar agent-shell-session-strategy)
(defvar agent-shell-attention--pending)

(defvar-local agent-shell-dashboard--rows nil
  "Hash table mapping row ids to row plists in the current dashboard.")

(defun agent-shell-dashboard--directory (directory)
  "Return DIRECTORY as an expanded directory name."
  (file-name-as-directory (expand-file-name directory)))

(defun agent-shell-dashboard--parent-directory (directory)
  "Return DIRECTORY's parent directory, or nil at the filesystem root."
  (let* ((directory (agent-shell-dashboard--directory directory))
         (parent (file-name-directory (directory-file-name directory))))
    (unless (or (null parent) (equal parent directory))
      (file-name-as-directory parent))))

(defun agent-shell-dashboard--row-id (directory)
  "Return stable row id for DIRECTORY."
  (directory-file-name (agent-shell-dashboard--directory directory)))

(defun agent-shell-dashboard--agent-worktree-folder-p (directory)
  "Return non-nil when DIRECTORY is directly below `.agent-shell/worktrees'."
  (let* ((directory (agent-shell-dashboard--directory directory))
         (parent (agent-shell-dashboard--parent-directory directory))
         (grandparent (and parent
                           (agent-shell-dashboard--parent-directory parent))))
    (and parent grandparent
         (string= (file-name-nondirectory (directory-file-name parent))
                  "worktrees")
         (string= (file-name-nondirectory (directory-file-name grandparent))
                  ".agent-shell"))))

(defun agent-shell-dashboard--worktree-folder-for-directory (directory)
  "Return the `.agent-shell/worktrees/NAME' ancestor for DIRECTORY."
  (let ((probe (agent-shell-dashboard--directory directory))
        found)
    (while (and probe (not found))
      (when (agent-shell-dashboard--agent-worktree-folder-p probe)
        (setq found probe))
      (setq probe (agent-shell-dashboard--parent-directory probe)))
    found))

(defun agent-shell-dashboard--agent-shell-root-for-directory (directory)
  "Return nearest ancestor of DIRECTORY containing `.agent-shell'."
  (when-let* ((root (locate-dominating-file directory ".agent-shell")))
    (agent-shell-dashboard--directory root)))

(defun agent-shell-dashboard--directory-subdirs (directory)
  "Return immediate child directories of DIRECTORY."
  (when (file-directory-p directory)
    (seq-filter #'file-directory-p
                (directory-files directory t directory-files-no-dot-files-regexp))))

(defun agent-shell-dashboard--worktree-children (directory)
  "Return worktree child folders below DIRECTORY."
  (when (file-directory-p directory)
    (seq-map #'agent-shell-dashboard--directory
             (agent-shell-dashboard--directory-subdirs directory))))

(defun agent-shell-dashboard--configured-folders ()
  "Return worktree folders found from configured search directories."
  (let (folders)
    (dolist (directory agent-shell-dashboard-worktree-search-directories)
      (let* ((directory (agent-shell-dashboard--directory directory))
             (candidates (append (list directory)
                                 (agent-shell-dashboard--directory-subdirs directory))))
        (dolist (candidate candidates)
          (cond
           ((and (string= (file-name-nondirectory (directory-file-name candidate))
                          "worktrees")
                 (let ((parent (agent-shell-dashboard--parent-directory candidate)))
                   (and parent
                        (string= (file-name-nondirectory
                                  (directory-file-name parent))
                                 ".agent-shell"))))
            (setq folders (append (agent-shell-dashboard--worktree-children candidate)
                                  folders)))
           ((agent-shell-dashboard--agent-worktree-folder-p candidate)
            (push (agent-shell-dashboard--directory candidate) folders))
           (t
            (let ((worktrees (expand-file-name ".agent-shell/worktrees" candidate)))
              (when (file-directory-p
                     (expand-file-name ".agent-shell/transcripts" candidate))
                (push (agent-shell-dashboard--directory candidate) folders))
              (setq folders
                    (append (agent-shell-dashboard--worktree-children worktrees)
                            folders))))))))
    folders))

(defun agent-shell-dashboard--shell-buffers ()
  "Return live `agent-shell-mode' buffers."
  (if (fboundp 'agent-shell-buffers)
      (seq-filter #'buffer-live-p (agent-shell-buffers))
    (seq-filter (lambda (buffer)
                  (with-current-buffer buffer
                    (derived-mode-p 'agent-shell-mode)))
                (buffer-list))))

(defun agent-shell-dashboard--live-folders ()
  "Return row folders inferred from live agent-shell buffers."
  (delq nil
        (mapcar
         (lambda (buffer)
           (with-current-buffer buffer
             (let ((directory (or (ignore-errors (agent-shell-cwd))
                                  default-directory)))
               (or (agent-shell-dashboard--worktree-folder-for-directory directory)
                   (agent-shell-dashboard--agent-shell-root-for-directory directory)
                   (and directory (agent-shell-dashboard--directory directory))))))
         (agent-shell-dashboard--shell-buffers))))

(defun agent-shell-dashboard--discover-folders ()
  "Return de-duplicated dashboard row folders."
  (let ((seen (make-hash-table :test #'equal))
        folders)
    (dolist (folder (append (agent-shell-dashboard--live-folders)
                            (agent-shell-dashboard--configured-folders)))
      (when (and folder (file-directory-p folder))
        (let ((id (agent-shell-dashboard--row-id folder)))
          (unless (gethash id seen)
            (puthash id t seen)
            (push (agent-shell-dashboard--directory folder) folders)))))
    (sort (nreverse folders) #'string-lessp)))

(defun agent-shell-dashboard--buffer-directory (buffer)
  "Return BUFFER's active agent-shell directory."
  (with-current-buffer buffer
    (when-let* ((directory (or (ignore-errors (agent-shell-cwd))
                               default-directory)))
      (agent-shell-dashboard--directory directory))))

(defun agent-shell-dashboard--directory-prefix-p (directory folder)
  "Return non-nil when DIRECTORY is FOLDER or below it."
  (let ((directory (agent-shell-dashboard--directory directory))
        (folder (agent-shell-dashboard--directory folder)))
    (when (eq system-type 'windows-nt)
      (setq directory (downcase directory)
            folder (downcase folder)))
    (string-prefix-p folder directory)))

(defun agent-shell-dashboard--folder-records (folders)
  "Return FOLDERS as row records, most specific folder first."
  (sort
   (mapcar (lambda (folder)
             (let ((directory (agent-shell-dashboard--directory folder)))
               (list (agent-shell-dashboard--row-id directory)
                     directory
                     folder)))
           folders)
   (lambda (left right)
     (> (length (cadr left))
        (length (cadr right))))))

(defun agent-shell-dashboard--folder-record-for-directory (directory records)
  "Return the most specific folder record containing DIRECTORY."
  (when directory
    (let ((directory (agent-shell-dashboard--directory directory))
          found)
      (while (and records (not found))
        (let ((record (car records)))
          (when (agent-shell-dashboard--directory-prefix-p directory
                                                           (cadr record))
            (setq found record)))
        (setq records (cdr records)))
      found)))

(defun agent-shell-dashboard--buffer-folder-index (folders)
  "Return a hash table mapping row ids in FOLDERS to live buffers."
  (let ((records (agent-shell-dashboard--folder-records folders))
        (index (make-hash-table :test #'equal)))
    (dolist (folder folders)
      (puthash (agent-shell-dashboard--row-id folder) nil index))
    (dolist (buffer (agent-shell-dashboard--shell-buffers))
      (when-let* ((directory (agent-shell-dashboard--buffer-directory buffer))
                  (record (agent-shell-dashboard--folder-record-for-directory
                           directory records)))
        (push buffer (gethash (car record) index))))
    (maphash (lambda (id buffers)
               (puthash id (nreverse buffers) index))
             index)
    index))

(defun agent-shell-dashboard--folder-buffers (folder buffer-index)
  "Return live agent-shell buffers assigned to FOLDER from BUFFER-INDEX."
  (copy-sequence (gethash (agent-shell-dashboard--row-id folder) buffer-index)))

(defun agent-shell-dashboard--buffer-status (buffer)
  "Return the public `agent-shell-status' for BUFFER, or nil on failure."
  (when (buffer-live-p buffer)
    (ignore-errors
      (agent-shell-status :shell-buffer buffer))))

(defun agent-shell-dashboard--attention-pending-entry (buffer)
  "Return BUFFER's `agent-shell-attention' pending entry, or nil."
  (when (and (boundp 'agent-shell-attention--pending)
             (hash-table-p agent-shell-attention--pending))
    (gethash buffer agent-shell-attention--pending)))

(defun agent-shell-dashboard--attention-entry-label (entry)
  "Return the descriptive label stored in attention ENTRY."
  (cond
   ((plistp entry) (plist-get entry :label))
   ((consp entry) (car entry))
   ((stringp entry) entry)))

(defun agent-shell-dashboard--finished-unseen-p (buffer)
  "Return non-nil when BUFFER finished since it was last visited."
  (when-let* ((entry (agent-shell-dashboard--attention-pending-entry buffer)))
    (let ((label (agent-shell-dashboard--attention-entry-label entry)))
      (not (and (stringp label)
                (string-prefix-p "Permission:" label))))))

(defun agent-shell-dashboard--agent-state (buffers)
  "Return aggregate agent state for BUFFERS."
  (let ((statuses (mapcar #'agent-shell-dashboard--buffer-status buffers)))
    (cond
     ((memq 'blocked statuses) 'permission)
     ((memq 'busy statuses) 'busy)
     ((seq-some #'agent-shell-dashboard--finished-unseen-p buffers) 'finished-unseen)
     (buffers 'idle)
     (t 'none))))

(defun agent-shell-dashboard--agent-icon (state)
  "Return a propertized icon for aggregate STATE."
  (pcase state
    ('permission
     (propertize "⁈" 'face 'error 'help-echo "agent-shell is waiting for permission"))
    ('busy
     (propertize "τ" 'face 'warning 'help-echo "agent-shell is busy"))
    ('finished-unseen
     (propertize "⁇" 'face 'warning
                 'help-echo "agent-shell finished since last visit"))
    ('idle
     (propertize "✓" 'face 'success 'help-echo "agent-shell is idle"))
    (_
     (propertize "∅" 'face 'shadow 'help-echo "no live agent-shell"))))

(defun agent-shell-dashboard--git-directories (folder)
  "Return FOLDER and one-level children that look like Git working trees."
  (seq-filter
   (lambda (directory)
     (file-exists-p (expand-file-name ".git" directory)))
   (cons (agent-shell-dashboard--directory folder)
         (agent-shell-dashboard--directory-subdirs folder))))

(defun agent-shell-dashboard--git-output (directory &rest args)
  "Run git in DIRECTORY with ARGS and return trimmed stdout or nil."
  (when (executable-find "git")
    (with-temp-buffer
      (when (zerop (apply #'process-file "git" nil t nil
                          "-C" (agent-shell-dashboard--directory directory) args))
        (string-trim (buffer-string))))))

(defun agent-shell-dashboard--git-branch (directory)
  "Return current Git branch in DIRECTORY, or nil."
  (agent-shell-dashboard--git-output directory
                     "symbolic-ref" "--quiet" "--short" "HEAD"))

(defun agent-shell-dashboard--agent-shell-candidates (folder)
  "Return launch directories below FOLDER that contain `.agent-shell'."
  (let ((folder (agent-shell-dashboard--directory folder)))
    (cond
     ((file-directory-p (expand-file-name ".agent-shell" folder))
      (list folder))
     (t
      (seq-filter
       (lambda (directory)
         (file-directory-p (expand-file-name ".agent-shell" directory)))
       (agent-shell-dashboard--directory-subdirs folder))))))

(defun agent-shell-dashboard--launch-directory (folder)
  "Return agent-shell launch directory for FOLDER, prompting if ambiguous."
  (let ((candidates (or (agent-shell-dashboard--agent-shell-candidates folder)
                        (agent-shell-dashboard--git-directories folder)
                        (list folder))))
    (if (cdr candidates)
        (agent-shell-dashboard--directory
         (completing-read "Launch agent-shell in: "
                          (mapcar #'agent-shell-dashboard--directory candidates)
                          nil t))
      (agent-shell-dashboard--directory (car candidates)))))

(defun agent-shell-dashboard--buffer-titles (row)
  "Return live agent-shell buffer titles for ROW."
  (delete-dups
   (delq nil
         (mapcar (lambda (buffer)
                   (when (buffer-live-p buffer)
                     (string-trim (buffer-name buffer) "\\`[ *]+" "[ *]+\\'")))
                 (plist-get row :buffers)))))

(defun agent-shell-dashboard--title (folder row)
  "Return a title for FOLDER: buffer names, else a Git branch."
  (let ((titles (agent-shell-dashboard--buffer-titles row)))
    (cond
     ((cdr titles) (string-join titles " | "))
     (titles (car titles))
     ((seq-some #'agent-shell-dashboard--git-branch
                (agent-shell-dashboard--git-directories folder)))
     (t (propertize "<unknown>" 'face 'shadow)))))

(defun agent-shell-dashboard--truncate-left (text width)
  "Return TEXT shortened from the left to fit WIDTH columns."
  (let ((text-width (string-width text))
        (ellipsis "..."))
    (cond
     ((<= width 0) "")
     ((<= text-width width) text)
     ((<= width (string-width ellipsis))
      (truncate-string-to-width text text-width (- text-width width)))
     (t
      (concat ellipsis
              (truncate-string-to-width text text-width
                                        (- text-width
                                           (- width (string-width ellipsis)))))))))

(defun agent-shell-dashboard--folder-display (folder)
  "Return display text for FOLDER."
  (let* ((path (abbreviate-file-name (directory-file-name folder)))
         (display (agent-shell-dashboard--truncate-left
                   path agent-shell-dashboard--folder-column-width)))
    (propertize display 'help-echo path)))

(defun agent-shell-dashboard--entry (row)
  "Return tabulated list entry for ROW."
  (let ((folder (plist-get row :folder)))
    (list (agent-shell-dashboard--row-id folder)
          (vector
           (agent-shell-dashboard--agent-icon (plist-get row :agent-state))
           (agent-shell-dashboard--folder-display folder)
           (agent-shell-dashboard--title folder row)))))

(defun agent-shell-dashboard--make-row (folder buffer-index)
  "Build the row plist for FOLDER using BUFFER-INDEX."
  (let ((buffers (agent-shell-dashboard--folder-buffers folder buffer-index)))
    (list :folder (agent-shell-dashboard--directory folder)
          :buffers buffers
          :agent-state (agent-shell-dashboard--agent-state buffers))))

(defun agent-shell-dashboard--print ()
  "Print dashboard entries and preserve the current row when possible."
  (let ((id (tabulated-list-get-id)))
    (tabulated-list-print)
    (when id
      (agent-shell-dashboard--goto-row-id id))))

(defun agent-shell-dashboard--goto-row-id (id)
  "Move point to dashboard row ID when it is still visible."
  (goto-char (point-min))
  (while (and (not (eobp))
              (not (equal (get-text-property (point) 'tabulated-list-id) id)))
    (forward-line 1)))

;;;###autoload
(defun agent-shell-dashboard-refresh ()
  "Refresh agent-shell rows in the current dashboard."
  (interactive)
  (unless (derived-mode-p 'agent-shell-dashboard-mode)
    (user-error "Not in an agent-shell dashboard buffer"))
  (let* ((folders (agent-shell-dashboard--discover-folders))
         (buffer-index (agent-shell-dashboard--buffer-folder-index folders))
         (rows (make-hash-table :test #'equal))
         (entries nil))
    (dolist (folder folders)
      (let ((row (agent-shell-dashboard--make-row folder buffer-index)))
        (puthash (agent-shell-dashboard--row-id folder) row rows)
        (push (agent-shell-dashboard--entry row) entries)))
    (setq agent-shell-dashboard--rows rows
          tabulated-list-entries (nreverse entries))
    (agent-shell-dashboard--print)))

(defun agent-shell-dashboard--row-at-point ()
  "Return cached dashboard row at point."
  (let ((id (tabulated-list-get-id)))
    (or (and id (gethash id agent-shell-dashboard--rows))
        (user-error "No dashboard row at point"))))

(defun agent-shell-dashboard--row-buffer (row)
  "Return preferred live agent-shell buffer for ROW, or nil.
Ask which one to use when ROW has multiple live buffers."
  (let ((buffers (seq-filter #'buffer-live-p (plist-get row :buffers))))
    (pcase buffers
      ('nil nil)
      (`(,only) only)
      (_ (let* ((choices (mapcar (lambda (buffer)
                                   (cons (buffer-name buffer) buffer))
                                 buffers))
                (choice (completing-read "Agent-shell buffer: " choices nil t)))
           (cdr (assoc choice choices)))))))

(defun agent-shell-dashboard--start (row strategy)
  "Launch an agent-shell for ROW with session STRATEGY."
  (let* ((launch-directory
          (agent-shell-dashboard--launch-directory (plist-get row :folder)))
         (default-directory launch-directory)
         (agent-shell-cwd-function (lambda () launch-directory)))
    (agent-shell--start
     :config (or (and (fboundp 'agent-shell--resolve-preferred-config)
                      (agent-shell--resolve-preferred-config))
                 (agent-shell-select-config :prompt "Start new agent: "))
     :session-strategy strategy)))

;;;###autoload
(defun agent-shell-dashboard-visit ()
  "Visit the agent-shell of the current row, or start one."
  (interactive)
  (let ((row (agent-shell-dashboard--row-at-point)))
    (if-let* ((buffer (agent-shell-dashboard--row-buffer row)))
        (pop-to-buffer buffer)
      (agent-shell-dashboard--start row 'prompt))))

;;;###autoload
(defun agent-shell-dashboard-resume ()
  "Resume the latest agent-shell session in the current row's folder."
  (interactive)
  (agent-shell-dashboard--start (agent-shell-dashboard--row-at-point) 'latest))

(defun agent-shell-dashboard-rename-buffer ()
  "Rename the live agent-shell buffer on the current row."
  (interactive)
  (if-let* ((buffer (agent-shell-dashboard--row-buffer
                     (agent-shell-dashboard--row-at-point))))
      (progn
        (with-current-buffer buffer
          (call-interactively #'agent-shell-rename-buffer))
        (agent-shell-dashboard-refresh))
    (user-error "No live agent-shell buffer on this row")))

(defun agent-shell-dashboard--linked-git-worktree-p (directory)
  "Return non-nil when DIRECTORY has a linked-worktree `.git' file."
  (let ((dotgit (expand-file-name ".git" directory)))
    (and (file-regular-p dotgit)
         (with-temp-buffer
           (insert-file-contents dotgit nil 0 4096)
           (goto-char (point-min))
           (looking-at "gitdir:[ \t]+")))))

(defun agent-shell-dashboard--git-common-dir (directory)
  "Return Git common dir for linked worktree DIRECTORY."
  (when-let* ((common (agent-shell-dashboard--git-output directory
                                       "rev-parse" "--git-common-dir")))
    (if (file-name-absolute-p common)
        common
      (expand-file-name common directory))))

(defun agent-shell-dashboard--remove-git-worktree-link (directory)
  "Remove Git worktree metadata for linked worktree DIRECTORY."
  (when (agent-shell-dashboard--linked-git-worktree-p directory)
    (if-let* ((common-dir (agent-shell-dashboard--git-common-dir directory)))
        (let ((default-directory
               (or (agent-shell-dashboard--parent-directory directory)
                   default-directory)))
          (with-temp-buffer
            (let ((exit (process-file "git" nil t nil
                                      (concat "--git-dir=" common-dir)
                                      "worktree" "remove" "--force"
                                      (agent-shell-dashboard--directory directory))))
              (unless (zerop exit)
                (unless (yes-or-no-p
                         (format "git worktree remove failed for %s. Delete anyway? "
                                 directory))
                  (error "%s" (string-trim (buffer-string))))))))
      (unless (yes-or-no-p
               (format "Could not determine common Git dir for %s. Delete anyway? "
                       directory))
        (user-error "Could not determine common Git dir for %s" directory))
      (message "Could not determine common Git dir for %s; deleting anyway"
               directory))))

(defun agent-shell-dashboard-delete-worktree ()
  "Remove Git worktree links and delete the current agent-shell worktree folder."
  (interactive)
  (let* ((row (agent-shell-dashboard--row-at-point))
         (folder (plist-get row :folder)))
    (unless (agent-shell-dashboard--agent-worktree-folder-p folder)
      (user-error "Refusing to delete non-agent-shell worktree folder: %s"
                  folder))
    (when (yes-or-no-p
           (format "Delete %s, including one-level Git worktree links? "
                   (abbreviate-file-name folder)))
      (dolist (buffer (plist-get row :buffers))
        (when (buffer-live-p buffer)
          (kill-buffer buffer)))
      (dolist (directory (agent-shell-dashboard--git-directories folder))
        (agent-shell-dashboard--remove-git-worktree-link directory))
      (when (file-directory-p folder)
        (delete-directory folder t))
      (agent-shell-dashboard-refresh)
      (message "Deleted %s" (abbreviate-file-name folder)))))

(defvar agent-shell-dashboard-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "RET") #'agent-shell-dashboard-visit)
    (define-key map (kbd "r") #'agent-shell-dashboard-resume)
    (define-key map (kbd "R") #'agent-shell-dashboard-rename-buffer)
    (define-key map (kbd "g") #'agent-shell-dashboard-refresh)
    (define-key map (kbd "D") #'agent-shell-dashboard-delete-worktree)
    map)
  "Keymap for `agent-shell-dashboard-mode'.")

(define-derived-mode agent-shell-dashboard-mode tabulated-list-mode "Agent-Shell-Dashboard"
  "Major mode for the agent-shell worktree dashboard."
  (setq tabulated-list-format
        (vector
         (list "A" 2 t)
         (list "Folder" agent-shell-dashboard--folder-column-width t)
         (list "Title" 0 t)))
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key nil)
  (setq-local header-line-format
              "RET: visit  r: resume  R: rename  g: refresh  D: delete worktree")
  (setq-local revert-buffer-function
              (lambda (_ignore-auto _noconfirm)
                (agent-shell-dashboard-refresh)))
  (tabulated-list-init-header))

;;;###autoload
(defun agent-shell-dashboard ()
  "Open the agent-shell worktree dashboard."
  (interactive)
  (let* ((buffer (get-buffer-create agent-shell-dashboard--buffer-name))
         (id (with-current-buffer buffer (tabulated-list-get-id))))
    (with-current-buffer buffer
      ;; Always re-run setup: a buffer left over from an earlier version of
      ;; this file would otherwise keep a stale `tabulated-list-format'.
      (agent-shell-dashboard-mode)
      (agent-shell-dashboard-refresh)
      (when id
        (agent-shell-dashboard--goto-row-id id)))
    (pop-to-buffer buffer)))

(provide 'agent-shell-dashboard)

;;; agent-shell-dashboard.el ends here
