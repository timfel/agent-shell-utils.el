;;; agent-shell-bwrap.el --- Bubblewrap command prefix for agent-shell -*- lexical-binding: t -*-

;; Copyright (C) 2026 Tim Felgentreff

;; Author: Tim Felgentreff
;; URL: https://github.com/timfel/agent-shell-utils
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (agent-shell "0.55.1"))
;; Keywords: tools, convenience

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Optional `bwrap' and `systemd-run' command prefix for `agent-shell'
;; processes.  Enable with `agent-shell-bwrap-mode' or set
;; `agent-shell-command-prefix' to `agent-shell-bwrap-command-prefix'.

;; `agent-shell-island-mode' builds the same prefix, but additionally
;; isolates the process and network namespaces (`--unshare-pid',
;; `--unshare-net'), so agents in those shells cannot see or signal
;; processes outside their own command, and have no network access at
;; all.  Network isolation does not stop AF_UNIX connections, so the
;; docker and podman sockets are masked there too: the daemon would
;; reach the network (and the host) anyway.

;; Both modes pass `--not-a-security-boundary': a setup step that
;; cannot be honoured should degrade the sandbox instead of breaking
;; the agent shell.

;; Shells whose `default-directory' is remote (TRAMP) get no prefix at
;; all: their agent is spawned on the other machine, where neither
;; `systemd-run' --user nor `bwrap' exists in that user's session.

;;; Code:

(require 'agent-shell)
(require 'agent-shell-utils)
(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defvar agent-shell-bwrap-enabled t
  "When non-nil, use `bwrap' when it is available.")

(defcustom agent-shell-bwrap-cpu-limit 4
  "Maximum CPU quota, in CPUs, to request through systemd."
  :type 'integer
  :group 'agent-shell-utils)

(defcustom agent-shell-bwrap-memory-limit-gb 32
  "Maximum memory limit, in GiB, to request through systemd."
  :type 'integer
  :group 'agent-shell-utils)

(defcustom agent-shell-bwrap-memory-fraction 0.8
  "Fraction of host memory to request through systemd."
  :type 'number
  :group 'agent-shell-utils)

(defcustom agent-shell-bwrap-temp-prefix "/tmp/agent-shell-session"
  "Prefix used when creating per-session temporary directories."
  :type 'string
  :group 'agent-shell-utils)

(defcustom agent-shell-bwrap-cleanup-temp-days 6
  "Delete stale temp directories older than this many days.

Set to nil to disable cleanup."
  :type '(choice (const :tag "Disable cleanup" nil) integer)
  :group 'agent-shell-utils)

(defcustom agent-shell-bwrap-dirs
  '(("./" . w)
    ("~/.cache" . w)
    ("~/.cline" . w)
    ("~/.codex" . w)
    ("~/.config/goose" . w)
    ("~/.config/opencode" . w)
    ("~/.local/share/goose" . w)
    ("~/.local/state/goose" . w)
    ("~/.local/share/opencode" . w)
    ("~/.eclipse" . w)
    ("~/.gradle" . w)
    ("~/.hermes" . w)
    ("~/.m2" . w)
    ("~/.mx" . w)
    ("~/.npm" . w)
    ("~/.opencode" . w)
    ("~/.pi" . w)
    ("~/dev/.metadata" . w)
    ("~/dev/ci-overlays/.git" . w)
    ("~/dev/graal/.git" . w)
    ("~/dev/graal-enterprise/.git" . w)
    ("~/dev/graalpython/.git" . w)
    ("~/dev/eclipse" . w)
    ("~/dev/mx" . w)
    ("../graal" . w)
    ("../graalos" . w)
    ("../graalos-image-builder" . w)
    ("../graal-enterprise" . w)
    ("../ci-overlays" . w)
    ("../mx" . w)

    ("~/.agents" . r)
    ("~/.bun" . r)
    ("~/.bundle" . r)
    ("~/.cargo" . r)
    ("~/.config" . r)
    ;; docker/buildx write state (activity files, plugin config) here,
    ;; so a read-only bind breaks `docker build' and `docker compose'.
    ("~/.docker" . w)
    ("~/.emacs.d" . r)
    ("~/.gitconfig" . r)
    ("~/.gitignore" . r)
    ("~/.local" . r)
    ("~/.npmrc" . r)
    ("~/.nvm" . r)
    ("~/.ol" . r)
    ("~/.ssh" . r)
    ("~/.pyenv" . r)
    ("~/.rustup" . r)
    ("~/.sdkman" . r)
    ("~/bin" . r)
    ("~/dotfiles" . r)
    ("~/dev" . r)

    ("~/.config/mc" . nil)
    ("~/.config/onedrive" . nil)
    ("~/.config/pulse" . nil)
    ("~/.config/rclone" . nil))
  "Paths that `agent-shell' bwrap sessions should bind."
  :type '(repeat file)
  :group 'agent-shell-utils)

(defvar agent-shell-bwrap--previous-command-prefix nil
  "Command prefix to restore when the sandbox modes are turned off.")

(defvar agent-shell-bwrap--activating nil
  "Non-nil while a sandbox mode is switching the other one off.")

(defun agent-shell-bwrap--activate (self prefix)
  "Install PREFIX as `agent-shell-command-prefix' for the SELF minor mode.

When SELF is off, restore the prefix saved before any sandbox mode was
enabled.  The sandbox modes are mutually exclusive, so turning SELF on
disables the other one first; `agent-shell-bwrap--activating' keeps that
switch from bouncing back and forth."
  (unless agent-shell-bwrap--activating
    (let ((agent-shell-bwrap--activating t))
      (dolist (mode '(agent-shell-bwrap-mode agent-shell-island-mode))
        (when (and (not (eq mode self))
                   (boundp mode)
                   (symbol-value mode))
          (funcall mode -1)))))
  (if (symbol-value self)
      (progn
        (setq agent-shell-bwrap--previous-command-prefix
              agent-shell-command-prefix)
        (setq agent-shell-command-prefix prefix))
    (when (eq agent-shell-command-prefix prefix)
      (setq agent-shell-command-prefix
            agent-shell-bwrap--previous-command-prefix))))

(defun agent-shell-bwrap--git-common-root (directory)
  "Return the Git common root for DIRECTORY, or DIRECTORY on failure."
  (let ((default-directory
         (file-name-as-directory (expand-file-name directory))))
    (with-temp-buffer
      (if (not (zerop (process-file "git" nil t nil "rev-parse" "--git-common-dir")))
          directory
        (let ((gitdir (string-trim (buffer-string))))
          (if (string-empty-p gitdir)
              directory
            (file-name-as-directory
             (expand-file-name gitdir default-directory))))))))

(defun agent-shell-bwrap--memory-limit ()
  "Return the systemd memory limit string, or nil when unavailable."
  (when-let* ((total-kib (ignore-errors (car (memory-info))))
              (total-gib (/ total-kib 1024.0 1024.0))
              (limit (max 1
                          (min agent-shell-bwrap-memory-limit-gb
                               (floor (* agent-shell-bwrap-memory-fraction
                                         total-gib))))))
    (format "MemoryMax=%dG" limit)))

(defun agent-shell-bwrap--systemd-prefix ()
  "Return the optional systemd command prefix."
  (when (executable-find "systemd-run" t)
    (let ((num-cpus (max 1 (min agent-shell-bwrap-cpu-limit
                                (/ (max 1 (num-processors)) 2)))))
      (append
       `("systemd-run"
         "--user"
         "--scope"
         "-p"
         ,(format "CPUQuota=%d00%%" num-cpus))
       (when-let ((memory (agent-shell-bwrap--memory-limit)))
         (list "-p" memory))
       '("--")))))

(defun agent-shell-bwrap--cleanup-temp-dirs ()
  "Delete stale temp directories created by this package."
  (when agent-shell-bwrap-cleanup-temp-days
    (let* ((directory (file-name-directory agent-shell-bwrap-temp-prefix))
           (prefix (file-name-nondirectory agent-shell-bwrap-temp-prefix))
           (cutoff (time-subtract
                    (current-time)
                    (days-to-time agent-shell-bwrap-cleanup-temp-days))))
      (when (file-directory-p directory)
        (dolist (path (directory-files directory t
                                       (concat "\\`" (regexp-quote prefix))))
          (when (and (file-directory-p path)
                     (time-less-p
                      (file-attribute-modification-time
                       (file-attributes path))
                      cutoff))
            (ignore-errors
              (message "Cleaning old temporary directory %s" path)
              (delete-directory path t))))))))

(defun agent-shell-bwrap--mask-path (path)
  "Return bwrap arguments that hide EXISTING socket file PATH."
  (when (file-exists-p path)
    (list "--ro-bind" "/dev/null" path)))

(defun agent-shell-bwrap--remote-buffer-p (buffer)
  "Whether BUFFER visits a remote (TRAMP) directory.

The sandbox wraps the process Emacs spawns on this machine, so it cannot
wrap one spawned through TRAMP."
  (and (buffer-live-p buffer)
       (file-remote-p (buffer-local-value 'default-directory buffer))))

;;;###autoload
(defun agent-shell-bwrap-command-prefix (buffer)
  "Return a command prefix for `agent-shell' BUFFER.

The prefix contains a `systemd-run' wrapper when configured and available.
When `agent-shell-bwrap-enabled' is non-nil and `bwrap' exists, the prefix
also creates a bubblewrap filesystem view.

Remote buffers get no prefix, see `agent-shell-bwrap--remote-buffer-p'."
  (unless (agent-shell-bwrap--remote-buffer-p buffer)
    (agent-shell-bwrap--prefix buffer nil)))

;;;###autoload
(defun agent-shell-island-command-prefix (buffer)
  "Like `agent-shell-bwrap-command-prefix' for BUFFER, but an offline island."
  (unless (agent-shell-bwrap--remote-buffer-p buffer)
    (agent-shell-bwrap--prefix buffer t)))

(defun agent-shell-bwrap--prefix (buffer no-network)
  "Return the systemd plus bwrap prefix, isolating the network if NO-NETWORK."
  (let ((default-directory
         (file-name-as-directory
          (or (and (buffer-live-p buffer)
                   (buffer-local-value 'default-directory buffer))
              default-directory)))
        (prefix (agent-shell-bwrap--systemd-prefix)))
    (if (not (and (executable-find "bwrap" t) agent-shell-bwrap-enabled))
        prefix
      (agent-shell-bwrap--cleanup-temp-dirs)
      (append
       prefix
       `(,"bwrap" "--die-with-parent" "--new-session"
         "--not-a-security-boundary"
         ,@(when no-network (list "--unshare-pid" "--unshare-net"))
         "--ro-bind" "/" "/"
         "--tmpfs" "/tmp"
         "--tmpfs" ,(getenv "HOME"))
       (thread-last
         (append
          (seq-map (lambda (e) (cons (expand-file-name (car e)) (cdr e)))
                   agent-shell-bwrap-dirs)
          (list (cons (agent-shell-bwrap--git-common-root default-directory) 'w)))
         (seq-sort (lambda (e1 e2) (string-lessp (car e1) (car e2))))
         (seq-filter (lambda (e) (file-exists-p (car e))))
         (seq-mapcat (lambda (e)
                       (let ((p (car e))
                             (m (cdr e)))
                         (cond
                          ((eq m 'w) (list "--bind" (file-truename p) p))
                          ((eq m 'r) (list "--ro-bind" (file-truename p) p))
                          (t (list "--tmpfs" p)))))))
       (unless no-network
         (mapcan
          (lambda (e)
            (if-let ((p (getenv e)))
                `("--setenv" ,e ,p)
              '()))
          '("HTTP_PROXY" "HTTPS_PROXY" "NO_PROXY")))
       ;; Unix sockets keep working across `--unshare-net', and both
       ;; daemons run outside every namespace this prefix sets up.
       (when no-network
         (let ((runtime (or (getenv "XDG_RUNTIME_DIR") "/run/user/1000")))
           (mapcan #'agent-shell-bwrap--mask-path
                   (list "/var/run/docker.sock" "/run/docker.sock"
                         (expand-file-name "docker.sock" runtime)
                         "/run/podman/podman.sock"
                         (expand-file-name "podman/podman.sock" runtime)))))
       `("--proc" "/proc"
         "--dev" "/dev"
         "--chdir" ,default-directory
         "--setenv" "HOME" ,(getenv "HOME")
         "--setenv" "XDG_CACHE_INNER" ,(expand-file-name ".agent-shell/xdgcache")
         "--setenv" "XDG_STATE_INNER" ,(expand-file-name ".agent-shell/xdgstate")
         "--setenv" "XDG_RUNTIME_INNER" ,(expand-file-name ".agent-shell/xdgruntime")
         "--")))))

;;;###autoload
(define-minor-mode agent-shell-island-mode
  "Use `agent-shell-island-command-prefix' for `agent-shell' commands.

This is `agent-shell-bwrap-mode' plus private process and network
namespaces, so `agent-shell' processes get no network access at all and
cannot see or signal processes outside their own sandbox.  The sandbox
modes are mutually exclusive: enabling this one turns off
`agent-shell-bwrap-mode', and disabling it restores whichever prefix was
active before the sandbox modes."
  :global t
  :lighter " AS-Island"
  :group 'agent-shell-utils
  (agent-shell-bwrap--activate
   'agent-shell-island-mode #'agent-shell-island-command-prefix))

;;;###autoload
(define-minor-mode agent-shell-bwrap-mode
  "Use `agent-shell-bwrap-command-prefix' for `agent-shell' commands.

The sandbox modes are mutually exclusive: enabling this one turns off
`agent-shell-island-mode', and disabling it restores whichever prefix was
active before the sandbox modes."
  :global t
  :lighter " AS-Bwrap"
  :group 'agent-shell-utils
  (agent-shell-bwrap--activate
   'agent-shell-bwrap-mode #'agent-shell-bwrap-command-prefix))

(provide 'agent-shell-bwrap)

;;; agent-shell-bwrap.el ends here
