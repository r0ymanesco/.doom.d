;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;; Place your private configuration here! Remember, you do not need to run 'doom
;; sync' after modifying this file!


;; Some functionality uses this to identify you, e.g. GPG configuration, email
;; clients, file templates and snippets.
(setq user-full-name "r0ymanesco"
      user-mail-address "r0ymanesco@gmail.com")

;; Doom exposes five (optional) variables for controlling fonts in Doom. Here
;; are the three important ones:
;;
;; + `doom-font'
;; + `doom-variable-pitch-font'
;; + `doom-big-font' -- used for `doom-big-font-mode'; use this for
;;   presentations or streaming.
;;
;; They all accept either a font-spec, font string ("Input Mono-12"), or xlfd
;; font string. You generally only need these two:
;; (setq doom-font (font-spec :family "monospace" :size 12 :weight 'semi-light)
;;       doom-variable-pitch-font (font-spec :family "sans" :size 13))

(setq doom-font (font-spec :size 18))

;; There are two ways to load a theme. Both assume the theme is installed and
;; available. You can either set `doom-theme' or manually load a theme with the
;; `load-theme' function. This is the default:
(setq doom-theme 'doom-dracula)


;; This fixes the pound key issue on UK MacOS keyboards
(global-set-key (kbd "M-3") '(lambda () (interactive) (insert "#")))


;; Ensure env vars are available in Emacs
(use-package exec-path-from-shell
  :config
  (when (or (memq window-system '(mac ns x))
            (daemonp))
    (exec-path-from-shell-copy-envs '("OPENAI_API_KEY" "OPENROUTER_API_KEY" "ANTHROPIC_API_KEY" "AWS_BEARER_TOKEN_BEDROCK"))
    (exec-path-from-shell-initialize)))


;; This determines the style of line numbers in effect. If set to `nil', line
;; numbers are disabled. For relative line numbers, set this to `relative'.
(setq display-line-numbers-type t)


;; pyenv
(require 'pyvenv)
(require 'pyenv-mode)

(defvar projectile-pyenv--manual-venvs (make-hash-table :test 'equal)
  "Hash table mapping project roots to manually set virtualenv paths.")

(defvar projectile-pyenv--last-project nil
  "Track the last project to avoid redundant activations.")

(defvar projectile-pyenv--skipped-projects (make-hash-table :test 'equal)
  "Hash table of projects where user declined to set venv manually.")

;; Helper to check if current project is a remote-sync project
(defun projectile-pyenv--remote-sync-project-p ()
  "Return remote TRAMP path if in a remote-sync project, nil otherwise."
  (when (and (bound-and-true-p remote-sync--projects)
             (projectile-project-p))
    (let* ((root (projectile-project-root))
           (normalized (directory-file-name (expand-file-name root))))
      (or (gethash normalized remote-sync--projects)
          (gethash (concat normalized "/") remote-sync--projects)
          (gethash root remote-sync--projects)))))

(defun projectile-pyenv--restart-lsp-if-needed ()
  "Restart LSP if active in current buffer."
  (when (and (bound-and-true-p lsp-mode)
             (fboundp 'lsp-workspace-restart)
             (lsp-workspaces))
    (let ((workspaces (lsp-workspaces)))
      (run-with-idle-timer 0.5 nil
                           (lambda ()
                             (dolist (ws workspaces)
                               (lsp-workspace-restart ws)))))))

(defun projectile-pyenv-mode-set ()
  "Set pyenv version matching project name or poetry environment."
  (let* ((project (projectile-project-name))
         (project-root (projectile-project-root))
         (pyenv-versions (pyenv-mode-versions))
         (venv-found nil))
    
    ;; First, clean up any previously activated venv
    (when (bound-and-true-p pyvenv-virtual-env)
      (pyvenv-deactivate))
    (pyenv-mode-unset)
    
    (when project-root
      (cond
       ;; First check for poetry.lock and activate poetry env
       ((file-exists-p (expand-file-name "poetry.lock" project-root))
        (let* ((default-directory project-root)
               (poetry-output (shell-command-to-string "poetry env info -p 2>&1"))
               (poetry-env-dir (string-trim poetry-output)))
          (if (and poetry-env-dir
                   (not (string= poetry-env-dir ""))
                   (not (string-match-p "could not find" (downcase poetry-env-dir)))
                   (not (string-match-p "no virtual environment" (downcase poetry-env-dir)))
                   (file-directory-p poetry-env-dir))
              (progn
                (pyvenv-activate poetry-env-dir)
                (setq venv-found t)
                (message "[venv] Activated poetry env: %s" poetry-env-dir))
            ;; Fallback: search in poetry's cache directory
            (let* ((poetry-cache-dir (expand-file-name "~/.cache/pypoetry/virtualenvs"))
                   (matching-venv (when (file-directory-p poetry-cache-dir)
                                    (car (directory-files poetry-cache-dir t
                                                          (concat "^" (regexp-quote project) "-"))))))
              (if (and matching-venv (file-directory-p matching-venv))
                  (progn
                    (pyvenv-activate matching-venv)
                    (setq venv-found t)
                    (message "[venv] Activated poetry cache env: %s" matching-venv))
                (message "[venv] Poetry project found but no virtualenv. Output: %s" poetry-env-dir))))))
       
       ;; Check for .python-version file (pyenv local version)
       ((file-exists-p (expand-file-name ".python-version" project-root))
        (let* ((version-file (expand-file-name ".python-version" project-root))
               (pyenv-version (string-trim (with-temp-buffer
                                             (insert-file-contents version-file)
                                             (buffer-string))))
               (venv-path (expand-file-name pyenv-version "~/.pyenv/versions")))
          (if (file-directory-p venv-path)
              (progn
                (pyvenv-activate venv-path)
                (setq venv-found t)
                (message "[venv] Activated from .python-version: %s" venv-path))
            (message "[venv] .python-version specifies '%s' but path not found: %s"
                     pyenv-version venv-path))))
       
       ;; Check if there's a .venv directory in the project
       ((file-directory-p (expand-file-name ".venv" project-root))
        (let ((venv-path (expand-file-name ".venv" project-root)))
          (pyvenv-activate venv-path)
          (setq venv-found t)
          (message "[venv] Activated .venv: %s" venv-path)))
       
       ;; Try exact project name match in pyenv
       ((member project pyenv-versions)
        (let ((venv-path (expand-file-name project "~/.pyenv/versions")))
          (pyvenv-activate venv-path)
          (setq venv-found t)
          (message "[venv] Activated pyenv: %s" venv-path)))
       
       ;; Try poetry style naming (.venv-projectname)
       ((member (concat ".venv-" project) pyenv-versions)
        (let ((venv-path (expand-file-name (concat ".venv-" project) "~/.pyenv/versions")))
          (pyvenv-activate venv-path)
          (setq venv-found t)
          (message "[venv] Activated pyenv (.venv-style): %s" venv-path)))
       
       ;; Check for common virtualenv directories
       (t
        (let ((common-venv-dirs '("venv" "env" ".env" "virtualenv")))
          (catch 'found
            (dolist (venv-dir common-venv-dirs)
              (let ((venv-path (expand-file-name venv-dir project-root)))
                (when (file-directory-p venv-path)
                  (pyvenv-activate venv-path)
                  (setq venv-found t)
                  (message "[venv] Activated %s: %s" venv-dir venv-path)
                  (throw 'found t)))))))))
    
    ;; Restart LSP if venv was activated
    (when venv-found
      (projectile-pyenv--restart-lsp-if-needed))
    
    ;; If no environment was found, optionally prompt
    (unless venv-found
      (message "[venv] No Python environment found for project: %s" project)
      (unless (gethash project-root projectile-pyenv--skipped-projects)
        (if (y-or-n-p "No Python environment found. Select manually?")
            (call-interactively 'projectile-pyenv-set-manual-venv)
          (puthash project-root t projectile-pyenv--skipped-projects))))))

(defun projectile-pyenv-set-manual-venv ()
  "Manually set a virtualenv. Delegates to remote-sync for remote projects."
  (interactive)
  (if (projectile-pyenv--remote-sync-project-p)
      ;; Remote project - use remote-sync selection
      (if (fboundp 'remote-sync-select-venv)
          (remote-sync-select-venv)
        (user-error "remote-sync not loaded"))
    ;; Local project - use local selection
    (let* ((venv-path (read-directory-name "Path to virtualenv: "
                                           (or (projectile-project-root) default-directory)
                                           nil t))
           (expanded-path (expand-file-name venv-path))
           (project-root (projectile-project-root)))
      (if (and (file-directory-p expanded-path)
               (or (file-exists-p (expand-file-name "bin/python" expanded-path))
                   (file-exists-p (expand-file-name "Scripts/python.exe" expanded-path))))
          (progn
            (when (bound-and-true-p pyvenv-virtual-env)
              (pyvenv-deactivate))
            (pyenv-mode-unset)
            (pyvenv-activate expanded-path)
            (setq projectile-pyenv--last-project project-root)
            ;; Store in hash table
            (puthash project-root expanded-path projectile-pyenv--manual-venvs)
            ;; Restart LSP
            (projectile-pyenv--restart-lsp-if-needed)
            (message "[venv] Manually activated: %s" expanded-path))
        (error "[venv] Invalid virtualenv path: %s (no python executable found)" expanded-path)))))

(defun projectile-pyenv-show-current-venv ()
  "Display the currently active Python virtualenv path."
  (interactive)
  (if (projectile-pyenv--remote-sync-project-p)
      ;; Remote project - show remote venv
      (if (fboundp 'remote-sync-show-venv)
          (remote-sync-show-venv)
        (message "[venv] remote-sync not loaded"))
    ;; Local project - show local venv
    (if (and (boundp 'pyvenv-virtual-env) pyvenv-virtual-env)
        (message "[venv] Current virtualenv: %s" pyvenv-virtual-env)
      (message "[venv] No Python virtualenv currently active"))))

(defun projectile-pyenv-auto-activate ()
  "Auto-activate Python virtualenv when opening a Python file in a new project.
Delegates to remote-sync for remote projects."
  (when (and (projectile-project-p)
             (not (equal (projectile-project-root)
                         projectile-pyenv--last-project)))
    (let ((project-root (projectile-project-root)))
      (setq projectile-pyenv--last-project project-root)
      ;; Check if this is a remote-sync project
      (if (projectile-pyenv--remote-sync-project-p)
          ;; Remote project - use remote-sync venv management
          (when (fboundp 'remote-sync--maybe-setup-python-venv)
            (remote-sync--maybe-setup-python-venv))
        ;; Local project - use local venv management
        (let ((manual-venv (gethash project-root projectile-pyenv--manual-venvs)))
          (if manual-venv
              ;; Restore manually set venv
              (progn
                (when (bound-and-true-p pyvenv-virtual-env)
                  (pyvenv-deactivate))
                (pyvenv-activate manual-venv)
                (projectile-pyenv--restart-lsp-if-needed)
                (message "[venv] Restored manual venv: %s" manual-venv))
            ;; Auto-detect venv
            (projectile-pyenv-mode-set)))))))

(add-hook 'python-mode-hook #'projectile-pyenv-auto-activate)
(add-hook 'python-ts-mode-hook #'projectile-pyenv-auto-activate)

;; Keybinding to manually set or show virtualenv path
(map! :leader
      :prefix "p"
      :desc "Set virtualenv path" "v" #'projectile-pyenv-set-manual-venv
      :desc "Show current venv" "V" #'projectile-pyenv-show-current-venv)


;; Magit
(require 'magit-todos)
(magit-todos-mode)

;; Ivy doesn't do anything special for `completing-read-multiple' (used by
;; e.g. Magit's multi-branch merge prompt), so it falls back to a plain
;; minibuffer textbox instead of a candidate list. Replace it with
;; `ivy-read': plain RET picks the candidate and finishes immediately
;; (matching the old single-branch behavior); `M-RET' picks it and
;; prompts again to add another, for the rare multi-branch merge.
(defvar +ivy-crm--continue nil)

(defun +ivy-crm-continue ()
  "Select the current candidate and prompt for another (multi-select)."
  (interactive)
  (setq +ivy-crm--continue t)
  (ivy-done))

(defun +ivy-completing-read-multiple
    (prompt collection &optional predicate require-match
     initial-input history def _inherit-input-method)
  (let ((keymap (make-sparse-keymap))
        (+ivy-crm--continue t)
        chosen sel (first t))
    (define-key keymap (kbd "M-RET") #'+ivy-crm-continue)
    (while +ivy-crm--continue
      (setq +ivy-crm--continue nil)
      (setq sel (ivy-read (if chosen
                               (format "%s[%s] " prompt
                                      (mapconcat #'identity (reverse chosen) ","))
                             prompt)
                          collection
                          :predicate predicate
                          :require-match require-match
                          :initial-input (and first initial-input)
                          :history history
                          :def def
                          :keymap keymap
                          :caller '+ivy-completing-read-multiple))
      (setq first nil)
      (unless (string= sel "")
        (push sel chosen)))
    (nreverse chosen)))

(advice-add 'completing-read-multiple :override #'+ivy-completing-read-multiple)


;; Aidermacs
(use-package aidermacs
  :bind (("C-c a" . aidermacs-transient-menu))
  :config
  ; Set API_KEY in .bashrc, that will automatically picked up by aider or in elisp
  (unless (getenv "OPENROUTER_API_KEY")
    (warn "OPENROUTER_API_KEY not set in environment")
    )
  (unless (getenv "OPENAI_API_KEY")
    (warn "OPENAI_API_KEY not set in environment")
    )
  (setq aidermacs-vterm-multiline-newline-key "S-<return>")
  ;; Enable file watching
  (setq aidermacs-watch-files t)
  ;; Using reasoning
  (setq aidermacs-extra-args '("--reasoning-effort" "medium"))
  :custom
  ; See the Configuration section below
  (aidermacs-default-chat-mode 'architect)
  (aidermacs-default-model "gpt-5.2")
  (aidermacs-architect-model "gpt-5.2")
  (aidermacs-editor-model "gpt-5.2")
  (aidermacs-weak-model "gpt-5.2")
  )


;; Remote-sync: seamless remote project editing with Mutagen
(add-to-list 'load-path (expand-file-name "lisp" doom-user-dir))

;; Defer loading until a command is invoked or a cached project file is opened
(use-package! remote-sync
  :defer t
  :commands (remote-sync-open
             remote-sync-clone
             remote-sync-open-project
             remote-sync-status
             remote-sync-list-projects
             remote-sync-remove-project
             remote-sync-cleanup
             remote-sync-run
             remote-sync-ghostel
             remote-sync-ghostel-select
             remote-sync-ghostel-project
             remote-sync-edit-ssh-config
             remote-sync-stop-daemon
             remote-sync-daemon-status
             remote-sync-select-venv
             remote-sync-detect-venv
             remote-sync-show-venv)
  :init
  ;; Auto-load when opening files in the cache directory
  (defun remote-sync--maybe-load ()
    "Load remote-sync if opening a file in the cache directory."
    (when (and buffer-file-name
               (string-prefix-p (expand-file-name "~/.remote-sync/")
                                (expand-file-name buffer-file-name)))
      (require 'remote-sync)))
  (add-hook 'find-file-hook #'remote-sync--maybe-load -90)  ; Run early, before LSP

  ;; Define keybindings before package loads (triggers autoload)
  (map! :leader
        (:prefix ("R" . "remote-sync")
         :desc "Open remote project"     "o" #'remote-sync-open
         :desc "Open synced project"     "O" #'remote-sync-open-project
         :desc "Sync status"             "s" #'remote-sync-status
         :desc "List projects"           "l" #'remote-sync-list-projects
         :desc "Remove project"          "d" #'remote-sync-remove-project
         :desc "Cleanup expired"         "x" #'remote-sync-cleanup
         :desc "Run command"             "r" #'remote-sync-run
         :desc "Terminal (smart)"        "t" #'remote-sync-ghostel
         :desc "Terminal (select host)"  "T" #'remote-sync-ghostel-select
         :desc "Terminal (project)"      "p" #'remote-sync-ghostel-project
         :desc "Edit SSH config"         "e" #'remote-sync-edit-ssh-config
         :desc "Stop daemon"             "q" #'remote-sync-stop-daemon
         :desc "Daemon status"           "?" #'remote-sync-daemon-status
         :desc "Select virtualenv"       "v" #'remote-sync-select-venv
         :desc "Detect virtualenv"       "V" #'remote-sync-detect-venv
         :desc "Show current venv"       "i" #'remote-sync-show-venv
         :desc "Disconnect TRAMP"        "D" #'my/tramp-disconnect-all)))

;; TRAMP optimizations for remote-sync
(after! tramp
  (setq tramp-verbose 1)
  ;; Use SSH ControlMaster for connection reuse, with shorter timeouts
  (setq tramp-ssh-controlmaster-options
        (concat "-o ControlMaster=auto "
                "-o ControlPath='~/.ssh/sockets/%%r@%%h-%%p' "
                "-o ControlPersist=600 "
                "-o ConnectTimeout=5 "
                "-o ServerAliveInterval=5 "
                "-o ServerAliveCountMax=2"))
  ;; Don't create .tramp_history on remote
  (setq tramp-histfile-override t)
  ;; Shorter timeout so Emacs doesn't hang if remote goes offline (5 seconds)
  (setq tramp-connection-timeout 5)
  ;; Set remote path with pyenv paths first
  (setq tramp-remote-path
        '("/home/ubuntu/.pyenv/shims"
          "/home/ubuntu/.pyenv/bin"
          tramp-own-remote-path
          tramp-default-remote-path
          "/bin" "/usr/bin" "/sbin" "/usr/sbin"
          "/usr/local/bin" "/usr/local/sbin"))

  ;; Use connection-local variables to ensure PATH is set correctly for AWS hosts
  (connection-local-set-profile-variables
   'remote-ec2-profile
   '((tramp-remote-path . ("/home/ubuntu/.pyenv/shims"
                           "/home/ubuntu/.pyenv/bin"
                           tramp-own-remote-path
                           tramp-default-remote-path
                           "/bin" "/usr/bin" "/sbin" "/usr/sbin"
                           "/usr/local/bin" "/usr/local/sbin"))))

  ;; Apply profile to connections
  (connection-local-set-profiles
   '(:application tramp :protocol "ssh" :machine "ec2-.*\\.compute.*\\.amazonaws\\.com")
   'remote-ec2-profile))

;; Quick command to kill all TRAMP connections when remote is down
(defun my/tramp-disconnect-all ()
  "Immediately disconnect all TRAMP connections.
Use this when you know the remote is down to avoid waiting for timeout."
  (interactive)
  (tramp-cleanup-all-connections)
  (tramp-cleanup-all-buffers)
  (message "All TRAMP connections disconnected"))

;; Track which remote projects have been explicitly opened this session
(defvar my/lsp-enabled-remote-projects (make-hash-table :test 'equal)
  "Remote projects where LSP has been explicitly enabled this session.")

;; Flag to indicate we're currently opening a remote project
(defvar my/lsp-opening-remote-project nil
  "Non-nil when actively opening a remote project via remote-sync or projectile.")

;; LSP auto-start prevention temporarily disabled for debugging
;; (defun my/lsp-maybe-defer-remote ()
;;   "Prevent LSP from auto-starting on remote projects not opened this session."
;;   (when (and buffer-file-name
;;              (not my/lsp-opening-remote-project)
;;              (string-prefix-p (expand-file-name "~/.remote-sync/")
;;                               (expand-file-name buffer-file-name)))
;;     (let ((project-root (or (projectile-project-root) default-directory)))
;;       (unless (gethash project-root my/lsp-enabled-remote-projects)
;;         (setq-local lsp-disabled-clients '(pyright pyright-remote ruff ty-ls pylsp pyls semgrep-ls))))))
;; (add-hook 'hack-local-variables-hook #'my/lsp-maybe-defer-remote)

;; Enable LSP for remote project when opened via remote-sync
(defun my/lsp-enable-for-remote-project ()
  "Mark current remote project as LSP-enabled for this session."
  (when-let ((root (projectile-project-root)))
    (when (string-prefix-p (expand-file-name "~/.remote-sync/")
                           (expand-file-name root))
      (puthash root t my/lsp-enabled-remote-projects))))

;; Set flag BEFORE remote-sync loads (catches first call)
(advice-add 'remote-sync-open :before
            (lambda (&rest _)
              (setq my/lsp-opening-remote-project t)))
(advice-add 'remote-sync-open-project :before
            (lambda (&rest _)
              (setq my/lsp-opening-remote-project t)))

;; Advise remote-sync-open to enable LSP for opened projects (after load)
(with-eval-after-load 'remote-sync
  (advice-add 'remote-sync-open :after
              (lambda (&rest _)
                (my/lsp-enable-for-remote-project)
                (run-with-timer 2 nil (lambda () (setq my/lsp-opening-remote-project nil)))))
  (advice-add 'remote-sync-open-project :after
              (lambda (&rest _)
                (my/lsp-enable-for-remote-project)
                (run-with-timer 2 nil (lambda () (setq my/lsp-opening-remote-project nil))))))

;; Also enable LSP when switching to remote project via projectile (SPC p p)
(defun my/lsp-enable-on-projectile-switch (project-path)
  "Enable LSP for remote PROJECT-PATH when switched via projectile."
  (when (and project-path
             (string-prefix-p (expand-file-name "~/.remote-sync/")
                              (expand-file-name project-path)))
    ;; Set the flag globally and clear after delay
    (setq my/lsp-opening-remote-project t)
    (puthash (expand-file-name project-path) t my/lsp-enabled-remote-projects)
    ;; Clear flag after 2 seconds to allow time for files to open
    (run-with-timer 2 nil (lambda () (setq my/lsp-opening-remote-project nil)))))

;; Advise multiple projectile functions to catch project switches
(advice-add 'projectile-switch-project-by-name :before
            (lambda (project-path &rest _)
              (my/lsp-enable-on-projectile-switch project-path)))

;; Also advise projectile-switch-project (the interactive command)
(advice-add 'projectile-switch-project :after
            (lambda (&rest _)
              (when-let ((root (projectile-project-root)))
                (my/lsp-enable-on-projectile-switch root))))

;; And counsel-projectile-switch-project if using ivy
(with-eval-after-load 'counsel-projectile
  ;; Set flag BEFORE switch so it's active when files open
  (advice-add 'counsel-projectile-switch-project :before
              (lambda (&rest _)
                (setq my/lsp-opening-remote-project t)))
  ;; After switch, add to hash table and clear flag after delay
  (advice-add 'counsel-projectile-switch-project :after
              (lambda (&rest _)
                (when-let ((root (projectile-project-root)))
                  (my/lsp-enable-on-projectile-switch root))
                (run-with-timer 2 nil (lambda () (setq my/lsp-opening-remote-project nil))))))

;; Set default-directory to remote path EARLY so LSP can find executables
(defun my/use-remote-default-directory ()
  "Set default-directory to remote TRAMP path for remote-sync projects.
This must run BEFORE LSP starts so executable-find works correctly."
  (when (and buffer-file-name
             (string-prefix-p (expand-file-name "~/.remote-sync/")
                              (expand-file-name buffer-file-name))
             (fboundp 'remote-sync--local-to-remote))
    (when-let ((remote-path (remote-sync--local-to-remote default-directory)))
      (setq-local default-directory remote-path))))

;; Add to hook with high priority (runs early)
(add-hook 'python-mode-hook #'my/use-remote-default-directory -90)
(add-hook 'python-ts-mode-hook #'my/use-remote-default-directory -90)


;; Configure LSP for remote-sync projects
(after! lsp-mode
  ;; Disable ty-ls globally so pyright is used
  (add-to-list 'lsp-disabled-clients 'ty-ls)
  ;; Disable our custom pyright-remote client - use default pyright
  (add-to-list 'lsp-disabled-clients 'pyright-remote)
  ;; Disable ruff LSP so it doesn't run alongside pyright
  (add-to-list 'lsp-disabled-clients 'ruff)
  ;; Skip automatic server installation prompts
  (setq lsp-enable-suggest-server-download nil))



;; LSP optimizations for remote projects only (reduce blocking)
(defun my/lsp-remote-optimizations ()
  "Apply LSP optimizations for remote files to reduce lag."
  (when (and buffer-file-name
             (string-prefix-p (expand-file-name "~/.remote-sync/")
                              (expand-file-name buffer-file-name)))
    ;; Longer delay before LSP acts after typing
    (setq-local lsp-idle-delay 0.8)
    ;; Disable on-type formatting (keystroke triggers server call)
    (setq-local lsp-enable-on-type-formatting nil)
    ;; Use Emacs indentation instead of LSP
    (setq-local lsp-enable-indentation nil)
    ;; Disable breadcrumb
    (setq-local lsp-headerline-breadcrumb-enable nil)
    ;; Require more chars before completion triggers
    (setq-local company-minimum-prefix-length 3)))

(add-hook 'lsp-mode-hook #'my/lsp-remote-optimizations)


;; Claude code
;; Layout of a godel task's workspace, left to right: the left side windows
;; (Treemacs and the godel sidebar, in slots of their own, so they stack
;; vertically), Claude, then magit or a diff once you open one (`SPC G g').
;; Until then Claude has the main window area to itself.
;; Side windows on the same side stack vertically, so Claude can't be a side
;; window next to the sidebar.  A task's main session (`*claude-code[REPO/SLUG]*', or
;; `*pi[REPO/SLUG]*' if its agent runs in Pi, which is laid out just like Claude)
;; is instead split off the left edge of the main window area, just right of the
;; sidebar, and dedicated so other displays (magit, diffs) don't take it over.
;; Every other session keeps claude-code-ide's own right side window: sessions in
;; projects that aren't godel tasks, and the extra instances (the godel walkthrough,
;; `:review').
;;
;; The main session's window is an ordinary one, not protected from
;; `delete-other-windows': `SPC w o' closes it like any window (`SPC c t'
;; brings it back), and so does ediff, which claude-code-ide starts for Claude's
;; edits.  Before that, claude-code-ide deletes the side windows, and after
;; ediff starts it shows Claude again, which lands here (with a smaller share, so
;; the diff gets most of the frame); quitting restores the saved layout.
;; This is a deliberate trade, not an oversight: as a side window Claude used to
;; survive `SPC w o', and giving this window `no-delete-other-windows' would
;; bring that back, but then ediff's own `delete-other-windows' would keep it at
;; its full 60% and squeeze the diff panes.
;;
;; This hooks claude-code-ide's display function with
;; `display-buffer-overriding-action' rather than a `display-buffer-alist'
;; entry: Doom's popup module swaps `display-buffer-alist' out after config.el
;; loads, which would drop a top-level entry.
(defvar my/claude-code-main-fraction 0.6
  "Share of the main window area (everything but the sidebar) Claude gets.")
(defvar my/claude-code-fractions '(0.6 0.4)
  "Fractions `claude-code-ide-toggle-width' switches between.")
(defvar my/claude-code-ediff-fraction 0.3
  "Share Claude gets when it is shown while a diff is up (see above).")
(defvar my/claude-code-side-widths '(150 100)
  "Widths `claude-code-ide-toggle-width' switches Claude's side windows between.
Paired with `my/claude-code-fractions': the first while Claude's share is the
first fraction.")

(defun my/claude-code-main-session-p (buffer)
  "Non-nil if BUFFER is the main session, Claude's or Pi's, of a godel task.
godel names those `*claude-code[REPO/SLUG]*' (`godel-agent-buffer-name') and
`*pi[REPO/SLUG]*' (`godel-pi-buffer-name'); other projects' sessions have no
slash, and extra instances have a `:instance'."
  (string-match-p "\\`\\*\\(?:claude-code\\|pi\\)\\[[^]:/]+/[^]:]+\\]\\*\\'" (buffer-name buffer)))

(defun my/claude-code-main-session-window-p (window)
  "Non-nil if WINDOW is a main-area window showing a task's main Claude session."
  (and (window-live-p window)
       (not (window-parameter window 'window-side))
       (my/claude-code-main-session-p (window-buffer window))))

(defun my/claude-code-side-session-window-p (window)
  "Non-nil if WINDOW is a Claude or Pi side window (not a task's main session)."
  (and (window-live-p window)
       (window-parameter window 'window-side)
       (string-match-p "\\`\\*\\(?:claude-code\\|pi\\)\\[" (buffer-name (window-buffer window)))))

(defun my/claude-code-ediff-up-p ()
  "Non-nil if an ediff control buffer is showing in the selected frame."
  (cl-some (lambda (w) (eq (buffer-local-value 'major-mode (window-buffer w)) 'ediff-mode))
           (window-list)))

(defun my/claude-code-fit-window (window &optional fraction)
  "Resize Claude's WINDOW to FRACTION (default `my/claude-code-main-fraction')
of the main area.
Does nothing if WINDOW is the whole main area (magit's window is closed):
there is nothing to share it with, and resizing it would eat into the sidebar."
  (unless (eq window (window-main-window))
    (let ((delta (- (round (* (or fraction my/claude-code-main-fraction)
                              (window-total-width (window-main-window))))
                    (window-total-width window))))
      (when (and (not (zerop delta)) (window-resizable-p window delta t))
        (window-resize window delta t)))))

(defun my/claude-code-reuse-window (buffer _alist)
  "Return BUFFER's window if it is showing, without touching it.
Not `display-buffer-reuse-window': like every action function it gets the
alist claude-code-ide builds for a side window, and applying that to a window
that's already showing Claude would give it `no-delete-other-windows' and
resize it to a fixed width (`SPC c l' shows a visible session again)."
  (get-buffer-window buffer))

(defun my/claude-code-display-over-folder (buffer _alist)
  "Display BUFFER in the main window if that shows only the session's folder.
That listing is what godel shows while Claude can't be (`godel-board-visit'),
and `my/claude-code-hide-advice' while it's hidden, so Claude takes its place
instead of a share beside it.  Returns nil if the main area shows anything
else, or more than one window."
  (let ((main (window-main-window))
        (folder (buffer-local-value 'default-directory buffer)))
    (when (and (window-live-p main)
               (with-current-buffer (window-buffer main)
                 (and (derived-mode-p 'dired-mode)
                      (file-equal-p default-directory folder))))
      (set-window-dedicated-p main nil)
      (set-window-buffer main buffer)
      main)))

(defun my/claude-code-display-left-of-main (buffer _alist)
  "Display BUFFER in a new window at the left edge of the main window area.
Takes `my/claude-code-main-fraction' of the main window area, or the smaller
`my/claude-code-ediff-fraction' while a diff is up.
The action alist is ignored on purpose: `display-buffer' merges in the one
claude-code-ide builds for a side window, whose `window-parameters' include
`no-delete-other-windows' (which would make this window survive ediff's
`delete-other-windows' and squeeze the diff) and whose `window-width' resizes
it to a fixed width."
  (when-let* ((window (display-buffer-in-direction
                       buffer '((direction . left) (window . main)))))
    (my/claude-code-fit-window window (if (my/claude-code-ediff-up-p)
                                          my/claude-code-ediff-fraction
                                        my/claude-code-main-fraction))
    window))

(defun my/claude-code-display-advice (orig buffer)
  "Show a task's main Claude session in the main window area (around ORIG).
It takes the whole area if nothing else is there, else a share on the left."
  (if (my/claude-code-main-session-p buffer)
      (let ((display-buffer-overriding-action
             '((my/claude-code-reuse-window my/claude-code-display-over-folder
                my/claude-code-display-left-of-main))))
        (funcall orig buffer))
    (funcall orig buffer)))
(advice-add 'claude-code-ide--display-buffer-in-side-window
            :around #'my/claude-code-display-advice)

(defun my/claude-code-show-folder-instead (window folder)
  "Show FOLDER in WINDOW, a session's, which can't be deleted.
See `my/claude-code-hide-advice'."
  (set-window-dedicated-p window nil)
  (set-window-buffer window (dired-noselect folder)))

(defun my/claude-code-hide-advice (orig session)
  "Hide SESSION's window even when it is the frame's main window (around ORIG).
`delete-window' refuses to delete the only window besides side windows, which
Claude's is until magit or a diff opens beside it.  Show the session's folder in
it instead, until Claude is shown again: `claude-code-ide-toggle' finds the
session by the current directory, so from there it can bring Claude back."
  (let* ((buffer (claude-code-ide-mcp-session-buffer session))
         (window (and buffer (get-buffer-window buffer))))
    (if (and window (not (window-deletable-p window)))
        (progn
          (claude-code-ide--touch-session session)
          (my/claude-code-show-folder-instead
           window (or (claude-code-ide-mcp-session-project-dir session)
                      (buffer-local-value 'default-directory buffer))))
      (funcall orig session))))
(advice-add 'claude-code-ide--toggle-existing-window
            :around #'my/claude-code-hide-advice)

;; When godel opens magit, a diff or a file beside Claude, Claude keeps its usual
;; share.
(defvar godel-agent-fit-session-function)
(setq godel-agent-fit-session-function #'my/claude-code-fit-window)

(defun claude-code-ide-toggle-width ()
  "Toggle Claude's width: 60% or 40% of the main window area.
Updates `my/claude-code-main-fraction' and resizes visible task sessions.  Claude's
side windows (the walkthrough, sessions outside godel tasks) switch between
fixed widths instead (`my/claude-code-side-widths')."
  (interactive)
  (let ((first (= my/claude-code-main-fraction (car my/claude-code-fractions))))
    (setq my/claude-code-main-fraction
          (if first (cadr my/claude-code-fractions) (car my/claude-code-fractions))
          claude-code-ide-window-width
          (if first (cadr my/claude-code-side-widths) (car my/claude-code-side-widths))))
  (let (main side)
    (dolist (win (window-list))
      (cond ((my/claude-code-main-session-window-p win)
             (setq main t)
             (my/claude-code-fit-window win))
            ((my/claude-code-side-session-window-p win)
             (setq side t)
             (let ((delta (- claude-code-ide-window-width (window-body-width win))))
               (when (window-resizable-p win delta t)
                 (window-resize win delta t))))))
    ;; Say what was resized: a share for task sessions, columns for side windows
    ;; (both when both are showing, or when none is: the setting still changed).
    (message "Claude Code width: %s"
             (string-join
              (delq nil
                    (list (when (or main (not side))
                            (format "%d%%" (round (* 100 my/claude-code-main-fraction))))
                          (when (or side (not main))
                            (format "%d columns" claude-code-ide-window-width))))
              " / "))))

(use-package! claude-code-ide
  :config
  ;; BEDROCK vars
  ;; (setenv "CLAUDE_CODE_USE_BEDROCK" "1")
  ;; (setenv "ANTHROPIC_MODEL" "us.anthropic.claude-opus-4-7")
  ;; (setenv "ANTHROPIC_SMALL_FAST_MODEL" "us.anthropic.claude-haiku-4-5-20251001-v1:0") ;; Sonnet 4.6: us.anthropic.claude-sonnet-4-6
  ;; (setenv "ANTHROPIC_CUSTOM_HEADERS" "anthropic-beta: context-1m-2025-08-07")
  ;; ND vars
  (setq claude-code-ide-cli-path "notdiamond-claude")
  (setq claude-code-ide-terminal-backend 'ghostel)
  (with-eval-after-load 'ghostel
    (setq ghostel-module-auto-install 'download)
    ;; Prevent ghostel from force-anchoring the window on keypress while in
    ;; evil normal/visual state. ghostel-scroll-on-input calls anchor-window
    ;; with force=t before keys reach evil, snapping the viewport to the
    ;; bottom before k/j can move point. We advice ghostel--on-user-input to
    ;; skip the anchor snap when evil is in a navigation state.
    (advice-add 'ghostel--on-user-input :around
                (defun +ghostel--skip-anchor-in-normal-state (orig-fn &rest args)
                  (if (and evil-ghostel-mode
                           (memq evil-state '(normal visual operator motion)))
                      (let ((ghostel-scroll-on-input nil))
                        (apply orig-fn args))
                    (apply orig-fn args)))))
  ;; Width of the right side window (the walkthrough, sessions outside godel
  ;; tasks); a task's main session is sized by `my/claude-code-main-fraction'.
  (setq claude-code-ide-window-width (car my/claude-code-side-widths))
  (claude-code-ide-emacs-tools-setup)  ; Optionally enable Emacs MCP tools
  (advice-add 'claude-code-ide-insert-at-mentioned :after
              (lambda (&rest _) (claude-code-ide-switch-to-buffer))))
;; In a godel task whose agent runs in Pi, these keys act on the Pi session.  The
;; other `SPC c' keys are Claude Code's own.
(defun my/pi-session ()
  "The Pi session you're in: this buffer, or the current godel task's; or nil."
  (and (featurep 'godel)
       (if (godel-pi-buffer-p (current-buffer))
           (current-buffer)
         (godel-board-pi-session))))

(defun my/agent-toggle ()
  "Show or hide the agent's window: Pi's in a Pi task, else Claude's."
  (interactive)
  (if-let* ((buffer (my/pi-session)))
      (let ((window (get-buffer-window buffer)))
        (cond ((null window) (claude-code-ide--display-buffer-in-side-window buffer))
              ((window-deletable-p window) (delete-window window))
              (t (my/claude-code-show-folder-instead
                  window (buffer-local-value 'default-directory buffer)))))
    (call-interactively #'claude-code-ide-toggle)))

(defun my/agent-send-prompt ()
  "Read a prompt in the minibuffer and send it to the agent: Pi's or Claude's."
  (interactive)
  (if-let* ((buffer (my/pi-session)))
      (godel-pi-send buffer (read-string "Pi prompt: "))
    (call-interactively #'claude-code-ide-send-prompt)))

(defun my/agent-send-escape ()
  "Press Escape in the agent's session, which interrupts it: Pi's or Claude's."
  (interactive)
  (if-let* ((buffer (my/pi-session)))
      (godel-pi-interrupt buffer)
    (call-interactively #'claude-code-ide-send-escape)))

(map! :leader
      :prefix ("c" . "Claude Code")
      :desc "Menu" "m" #'claude-code-ide-menu
      :desc "Start Claude Code for project" "s" #'claude-code-ide
      :desc "Continue conversation" "C" #'claude-code-ide-continue
      :desc "Resume conversation" "r" #'claude-code-ide-resume
      :desc "Stop for project" "q" #'claude-code-ide-stop
      :desc "Switch to project session buffer" "b" #'claude-code-ide-switch-to-buffer
      :desc "List sessions" "l" #'claude-code-ide-list-sessions
      :desc "Toggle window" "t" #'my/agent-toggle
      :desc "Toggle recent" "T" #'claude-code-ide-toggle-recent
      :desc "Toggle width" "w" #'claude-code-ide-toggle-width
      :desc "Send prompt" "p" #'my/agent-send-prompt
      :desc "Send selection (@)" "a" #'claude-code-ide-insert-at-mentioned
      :desc "Send escape" "e" #'my/agent-send-escape
      :desc "Check status" "S" #'claude-code-ide-check-status
      :desc "Show debug" "d" #'claude-code-ide-show-debug
      :desc "Clear debug" "D" #'claude-code-ide-clear-debug
      :desc "Setup Emacs tools" "E" #'claude-code-ide-emacs-tools-setup
) 

;; godel: agent development environment (lisp/godel, see lisp/godel/PLAN.md)
(add-to-list 'load-path (expand-file-name "lisp/godel" doom-user-dir))
(use-package! godel
  :commands (godel-board godel-new-task godel-sidebar-toggle godel-board-magit godel-logs-toggle
             godel-review-comment godel-review-delete-comment-at-point
             godel-review-menu godel-import-worktree godel-refresh-model-options)
  :config (godel-mode 1))
(map! :leader
      :prefix ("G" . "godel")
      :desc "Board" "a" #'godel-board
      :desc "New task" "n" #'godel-new-task
      :desc "Sidebar" "o" #'godel-sidebar-toggle
      :desc "Magit for this task" "g" #'godel-board-magit
      :desc "Not Diamond logs for this session" "l" #'godel-logs-toggle
      :desc "Comment on line/region" "c" #'godel-review-comment
      :desc "Delete comment at point" "x" #'godel-review-delete-comment-at-point
      :desc "Review menu" "v" #'godel-review-menu
      :desc "Import a worktree" "i" #'godel-import-worktree
      :desc "Refresh model list" "M" #'godel-refresh-model-options)

;; Markdown
(after! markdown-mode
  (add-hook 'markdown-mode-hook
            (lambda ()
              (markdown-toggle-markup-hiding 1)
              (markdown-toggle-inline-images)))
  (map! :map (markdown-mode-map gfm-mode-map)
        :localleader
        :desc "ETAF live split preview" "v" #'etaf-md-preview
        :desc "ETAF reader view"        "V" #'etaf-md-open
        (:prefix "t"
         :desc "Auto ETAF reader"       "v" #'+etaf-md-auto-mode)))

(map! :leader :prefix "o" :desc "Markdown reader (ETAF)" "m" #'etaf-md-open)
(set-popup-rule! "^\\*ETAF \\(?:Markdown\\|Outline\\)" :ignore t)

(after! etaf
  (setopt etaf-direction-scheme 'vim
          etaf-key-palette-open ";"
          etaf-key-standard-actions
          '((:refresh . "R")
            (:theme   . "T")
            (:search  . "/")
            (:close   . "q")
            (:palette . ";")
            (:actions . "."))))

(use-package! etaf-md
  :commands (etaf-md-open etaf-md-preview)
  :config
  (setopt etaf-md-keys
          '(("n" etaf-md-next-heading "Next heading")
            ("p" etaf-md-previous-heading "Previous heading")
            ("J" etaf-md-goto-heading "Jump to heading")
            ("c" etaf-md-toggle-toc "Toggle table of contents")
            ("S" etaf-md-toggle-spoilers "Toggle spoilers")
            ("K" etaf-md-preview-link "Preview link or symbol at point")
            ("e" etaf-md-goto-source "Jump to source line")
            ("o" etaf-md-goto-source "Jump to source line")
            ("v" etaf-md-toggle-split "Toggle live split view")
            ("f" etaf-md-follow-scroll "Toggle scroll follow")
            (:refresh etaf-md-reload "Reload document")
            (:theme etaf-md-cycle-theme "Cycle theme")
            ("[" etaf-md-narrower "Narrow reading column")
            ("]" etaf-md-wider "Widen reading column")
            (:close etaf-md-close "Close preview"))))

(defun +etaf-md--eligible-buffer-p (&optional buffer)
  "Return non-nil if BUFFER visits a local, readable, non-empty Markdown file."
  (and (buffer-live-p (or buffer (current-buffer)))
       (with-current-buffer (or buffer (current-buffer))
         (and (derived-mode-p 'markdown-mode 'markdown-ts-mode)
              (not (derived-mode-p 'godel-compose-mode))
              buffer-file-name
              (not (file-remote-p buffer-file-name))
              (file-readable-p buffer-file-name)
              (> (buffer-size) 0)))))

(defun +etaf-md--schedule-auto-open (&rest _)
  "Open the visited Markdown buffer in `etaf-md-open' after the command settles."
  (when (and +etaf-md-auto-mode
             (not noninteractive)
             (not (memq this-command '(godel-review-list-visit)))
             (+etaf-md--eligible-buffer-p))
    (let ((buf (current-buffer))
          (win (selected-window)))
      (when (eq (window-buffer win) buf)
        (run-at-time
         0 nil
         (lambda ()
           (when (and +etaf-md-auto-mode
                      (+etaf-md--eligible-buffer-p buf)
                      (window-live-p win)
                      (eq (window-buffer win) buf))
             (let ((prev-win (selected-window)))
               (select-window win 'norecord)
               (unwind-protect
                   (etaf-md-open (buffer-file-name buf))
                 (when (and (not (eq prev-win win))
                            (window-live-p prev-win))
                   (select-window prev-win 'norecord)))))))))))

(define-minor-mode +etaf-md-auto-mode
  "Automatically open existing Markdown files in `etaf-md-open' when visited."
  :global t
  :init-value nil
  (if +etaf-md-auto-mode
      (progn
        (dolist (fn '(find-file find-file-other-window find-file-other-frame))
          (advice-add fn :after #'+etaf-md--schedule-auto-open))
        (add-hook 'server-visit-hook #'+etaf-md--schedule-auto-open))
    (dolist (fn '(find-file find-file-other-window find-file-other-frame))
      (advice-remove fn #'+etaf-md--schedule-auto-open))
    (remove-hook 'server-visit-hook #'+etaf-md--schedule-auto-open)))

(+etaf-md-auto-mode 1)

;; Ranger
;; (ranger-override-dired-mode t)
(map! :leader :prefix "o" :desc "ranger" "D" #'ranger)

;; Org
;; If you use `org' and don't want your org files in the default location below,
;; change `org-directory'. It must be set before org loads!
(setq org-directory "~/Dropbox/org")
;; (setq org-default-notes-file "~/Dropbox/org/notes.org")
(setq org-log-done 'time)
(setq org-agenda-files (list "~/Dropbox/org/notebook/journal"))
(setq org-id-extra-files (directory-files-recursively "~/Dropbox/org/notebook/notes" "org"))
(setq org-id-extra-files (directory-files-recursively "~/Dropbox/org/bibliography/notes" "org"))

;; (after! org-capture
;;   (add-to-list 'org-capture-templates
;;                '("u" "Quick note" entry
;;                  (file+headline "~/Dropbox/org/notes.org" "Quick Notes")
;;                  "* %t %?\n%a" :kill-buffer t)
;;                )
;; )

;; (after! org-capture
;;   (add-to-list 'org-capture-templates
;;                '("v" "Quick todo" entry
;;                  (file+headline "~/Dropbox/org/notes.org" "Quick Notes")
;;                  "* TODO %t %?" :kill-buffer t)
;;                )
;; )

(setq org-todo-keywords
      '(
        (sequence "TODO(t)" "STRT(s)" "HOLD(h)" "MEETING(m)" "READ(r)" "|" "DONE(d)" "KILL(k)")
        (sequence "[ ](T)" "[-](S)" "|" "[X](D)")
        )
)
;; (setq org-todo-keyword-faces
;;       '(("TODO" . "green") ("STRT" . "blue") ("HOLD" . "orange") ("MEETING" . "yellow")
;;         ("KILL" . "red")))

(add-hook 'org-mode-hook (lambda () (org-superstar-mode 1)))

;; doesn't work for checkboxes
(defun org-summary-todo (n-done n-not-done)
  "Switch entry to DONE when all subentries are done, to TODO otherwise."
  (let (org-log-done org-log-states)   ; turn off logging
    (org-todo (if (= n-not-done 0) "DONE" "TODO"))))

(add-hook 'org-after-todo-statistics-hook #'org-summary-todo)
(add-hook 'org-trigger-hook 'save-buffer)

(defmacro ignore-args (fnc)
  "Return function that ignores its arguments and invokes FNC."
  `(lambda (&rest _rest)
     (funcall ,fnc)))
(advice-add 'org-schedule :after (ignore-args #'org-save-all-org-buffers))

;; (add-hook 'org-after-todo-state-change-hook 'save-buffer) -> doesn't actually save the file for some reason
;; Source: https://orgmode.org/manual/Breaking-Down-Tasks.html

(use-package! org-fragtog
  :after org
  :hook (org-mode . org-fragtog-mode)
  )

(use-package! org-appear
  :after org
  :hook (org-mode . org-appear-mode)
  :config (setq
           org-appear-autolinks t
           org-appear-autoentities t
           org-appear-autosubmarkers t))


;; ox-hugo
(with-eval-after-load 'org
  (map! :desc "org-hugo-export-wim-to-md" "C-c H" 'org-hugo-export-wim-to-md))


;; latex
;; (latex-preview-pane-enable)
;; (setq TeX-auto-save t)
;; (setq TeX-parse-self t)

;; Ebib
(map! :leader :prefix "o" :desc "Ebib" "B" 'ebib)
(use-package ebib
;; :bind (("C-c e" . ebib))
:ensure t
:config
(setq ebib-index-columns
(quote(
("Entry Key" 30 t)
("Author/Editor" 20 nil)
("Year" 6 t)
("Title" 60 t)
("keywords" 20 t))))
(setq ebib-bibtex-dialect 'biblatex
      ebib-preload-bib-files '("~/Dropbox/org/bibliography/bib/main.bib")
      ebib-file-search-dirs '("~/Sync/papers/pdf")
      ebib-notes-directory "~/Dropbox/org/bibliography/notes"
      ebib-use-timestamp t
      ebib-timestamp-format "%d.%m.%Y"
      ebib-index-window-size 50
      ebib-keywords (expand-file-name "~/Dropbox/org/bibliography/keywords.txt")
      ebib-keywords-add-new-to-canonical 0
      ebib-keywords-save-on-exit t
      ebib-reading-list-file "~/Dropbox/org/notebook/journal/reading_list.org"
      ebib-reading-list-todo-marker "READ")
(if (eq system-type 'darwin)
        (add-to-list 'ebib-file-associations '("pdf" . "open %s"))
        (add-to-list 'ebib-file-associations '("pdf" . nil)))
(advice-add 'bibtex-generate-autokey :around
              (lambda (orig-func &rest args)
                (replace-regexp-in-string ":" "" (apply orig-func args))))
(map! :map ebib-index-mode-map "B" #'ebib-biblio-import-doi)
(map! :map ebib-index-mode-map "F f" #'ebib-import-file)
(map! :map ebib-index-mode-map "C-x S" #'ebib-edit-strings)
(map! :map ebib-index-mode-map "C-x B" #'biblio-lookup)
(map! :map ebib-strings-mode-map "C-x a" #'ebib-add-string))
;; (setq ebib-window-vertical-split t)
;; (setq ebib-file-associations
;;       '(("pdf" . "open -a Skim %s")))

(require 'ebib-biblio)
(with-eval-after-load 'biblio
  (define-key biblio-selection-mode-map (kbd "e") #'ebib-biblio-selection-import))
;; (with-eval-after-load 'ebib
;;   (define-key ebib-index-mode-map (kbd "B") #'ebib-biblio-import-doi)
;;   (define-key ebib-index-mode-map (kbd "F f") #'ebib-import-file)
;;   (define-key ebib-index-mode-map (kbd "C-x S") #'ebib-edit-strings)
;;   (define-key ebib-strings-mode-map (kbd "C-x a") #'ebib-add-string))

;; (defun acm-pdf-url (doi)
;;   "Retrieve a DOI pdf from the ACM."
;;   (concat "https://dl.acm.org/doi/pdf/" doi))

;; (defun ieee-pdf-url (doi)
;;   "Retrieve a DOI pdf from the IEEE."
;;   (when (string-match "\\.\\([0-9]*\\)$" doi)
;;     (let ((doi-bit (match-string 1 doi)))
;;       (concat "https://ieeexplore.ieee.org/stampPDF/getPDF.jsp?tp=&arnumber=" doi-bit "&ref="))))

;; (defun springer-pdf-url (doi)
;;   "Retrieve a DOI pdf from the Springer."
;;   (concat "https://link.springer.com/content/pdf/" doi ".pdf"))

;; (defun arxiv-pdf-url (eprint)
;;   "Download an arXiv pdf based on it's EPRINT number."
;;   (concat "https://arxiv.org/pdf/" eprint ".pdf"))

;; (defun download-pdf-from-doi (key &optional doi publisher eprint journal organization url)
;;   "Download pdf from DOI with KEY name."
;;   (let ((pub  (or publisher ""))
;;         (epr  (or eprint ""))
;;         (jour (or journal ""))
;;         (org  (or organization ""))
;;         (link (or url "")))
;;     (url-copy-file (cond
;;                     ((not doi) link)
;;                     ((or (string-match "ACM" (s-upcase pub))
;;                          (string-match "association for computing machinery" (s-downcase pub)))
;;                      (acm-pdf-url doi))
;;                     ((string-match "arxiv" (s-downcase pub))
;;                      (arxiv-pdf-url epr))
;;                     ((or (string-match "IEEE" (s-upcase pub))
;;                          (string-match "IEEE" (s-upcase jour))
;;                          (string-match "IEEE" (s-upcase org)))
;;                      (ieee-pdf-url doi))
;;                     ((string-match "springer" (s-downcase pub))
;;                      (springer-pdf-url doi))
;;                     (t (error "Cannot possibly find the PDF any other way")))
;;                    (concat (car ebib-file-search-dirs) "/" key ".pdf"))))

;; (defun download-pdf-from-link (link key)
;;   (url-copy-file link
;;                  (concat (car ebib-file-search-dirs) "/" key ".pdf")))

;; (defun download-pdf-from-downloads (key)
;;   (copy-file (concat "~/Downloads/" key ".pdf")
;;              (concat (car ebib-file-search-dirs) "/" key ".pdf") t))

;; (defun get-bib-from-doi (doi)
;;   "Get the bibtex from DOI."
;;   (shell-command (concat "curl -L -H \"Accept: application/x-bibtex; charset=utf-8\" "
;;                          "https://doi.org/" doi)))

;; (defun ebib-download-pdf-from-doi ()
;;   "Download a PDF for the current entry."
;;   (interactive)
;;   (let* ((key (ebib--get-key-at-point))
;;          (doi (ebib-get-field-value "doi" key ebib--cur-db 'noerror 'unbraced 'xref))
;;          (publisher (ebib-get-field-value "publisher" key ebib--cur-db 'noerror 'unbraced 'xref))
;;          (eprinttype (ebib-get-field-value "eprinttype" key ebib--cur-db 'noerror 'unbraced 'xref))
;;          (eprint (ebib-get-field-value "eprint" key ebib--cur-db 'noerror 'unbraced 'xref))
;;          (journal (ebib-get-field-value "journal" key ebib--cur-db 'noerror 'unbraced 'xref))
;;          (journaltitle (ebib-get-field-value "journaltitle" key ebib--cur-db 'noerror 'unbraced 'xref))
;;          (organization (ebib-get-field-value "organization" key ebib--cur-db 'noerror 'unbraced 'xref))
;;          (url (ebib-get-field-value "url" key ebib--cur-db 'noerror 'unbraced 'xref)))
;;     (unless key
;;       (error "[Ebib] No key assigned to entry"))
;;     (download-pdf-from-doi key doi (or publisher eprinttype) eprint (or journal journaltitle) organization url)))

;; (defun ebib-check-file ()
;;   "Download a PDF for the current entry."
;;   (interactive)
;;   (let ((key (ebib--get-key-at-point)))
;;     (unless (file-exists-p (concat (car ebib-file-search-dirs) "/" key ".pdf"))
;;       (error "[Ebib] No PDF found"))))


;; Zettelkasten
;; (use-package org-zettelkasten
;;   :ensure t
;;   :config
;;   (add-hook 'org-mode-hook #'org-zettelkasten-mode))
;; (setq org-zettelkasten-directory "~/Dropbox/org")

;; (use-package zettelkasten
;;   :ensure t
;;   :config
;;   (zettelkasten-mode t))

;; (defun org-zettelkasten-search-current-id ()
;;     "Use `counsel-rg' to search for the current ID in all files."
;;     (interactive)
;;     (let ((current-id (org-entry-get nil "CUSTOM_ID")))
;;       (counsel-rg (concat "#" current-id) org-zettelkasten-directory "-g *.org" "ID: ")))

;; (defun r0ymanesco/incr-id (ident)
;;   (let* ((ident-list (append nil ident nil))
;;          (last-ident (last ident-list)))
;;     (setcar last-ident (+ (car last-ident) 1))
;;     (concat ident-list)))

;; (defun r0ymanesco/branch-id (ident)
;;   (if (string-match-p ".*[0-9]$" ident)
;;       (concat ident "a")
;;     (concat ident "1")))

;; (defun r0ymanesco/org-zettelkasten-create (incr newheading)
;;   (let* ((current-id (org-entry-get nil "CUSTOM_ID"))
;;          (next-id (funcall incr current-id)))
;;     (funcall newheading)
;;     (org-set-property "CUSTOM_ID" next-id)))

;; (defun org-zettelkasten-create-heading ()
;;   (r0ymanesco/org-zettelkasten-create
;;    'r0ymanesco/incr-id 'org-insert-heading))

;; (defun org-zettelkasten-create-subheading ()
;;   (r0ymanesco/org-zettelkasten-create
;;    'r0ymanesco/branch-id '(lambda () (org-insert-subheading ""))))

;; (defun org-zettelkasten-create-dwim ()
;;   (interactive)
;;   (let ((current-point (save-excursion
;;                          (org-back-to-heading)
;;                          (point)))
;;         (next-point (save-excursion
;;                       (org-forward-heading-same-level 1 t)
;;                       (point))))
;;     (if (= current-point next-point)
;;         (org-zettelkasten-create-heading)
;;         (org-zettelkasten-create-subheading))))


;; Tabs
(use-package centaur-tabs
  :config
  (centaur-tabs-group-by-projectile-project)
  :bind
  ("C-c h" . centaur-tabs-backward)
  ("C-c l" . centaur-tabs-forward)
  ("C-c d" . centaur-tabs--kill-this-buffer-dont-ask)
  ("C-c n" . centaur-tabs--create-new-tab)
  )


;; Rust
(add-to-list 'exec-path "~/.cargo/bin")

;; (with-eval-after-load 'rust-mode
;;   (define-key rust-mode-map (kbd "C-c C-r") 'my-cargo-run))

;; custom method to allow keyboard input
;; doesn't work...
(defun my-cargo-run ()
  "Build and run Rust code."
  (interactive)
  (rustic-cargo-run)
  (let (
      (orig-win (selected-window))
      (run-win (display-buffer (get-buffer "*Cargo Run*") nil 'visible))
    )
    (select-window run-win)
    (comint-mode)
    (read-only-mode 0)
    (select-window orig-win)
  )
)


;; ssh-deploy
;; - prefix = C-c C-z, f = forced upload, u = upload, d = download, x = diff, t = terminal, b = browse, h = shell
;; Need to setup passwordless copy to remote and project .dir-locals.el config
;; NOTE: hydra bindings don't work
;; NOTE: removed after-save hook to avoid non-project save errors, seems to work w/o. add back if problems occur
(use-package ssh-deploy
       :ensure t
       :hook ((find-file . ssh-deploy-find-file))
              ;; (after-save . ssh-deploy-after-save)
       :config
       (ssh-deploy-line-mode) ;; If you want mode-line feature
       (ssh-deploy-add-menu)) ;; If you want menu-bar feature


;; Show persp workspaces in the tab bar (frame-level, appears once).
;; Uses responsive truncation down to `my/tab-bar-min-label-width', then
;; switches to a scrollable subset centered on the active workspace so the
;; bar never wraps onto a second line.
;; Active tab styling uses a zero-width display marker because Emacs compares
;; tab-bar content with `equal' (ignoring text properties).

(defvar my/tab-bar-active-max-width 32
  "Maximum label width (in columns) for the active workspace tab.")

(defvar my/tab-bar-inactive-max-width 24
  "Maximum label width (in columns) for inactive tabs when all tabs fit.")

(defvar my/tab-bar-min-label-width 10
  "Minimum label width before switching to the scrollable subset.")

(defvar my/tab-bar-viewport-label-width 18
  "Maximum label width for inactive tabs in the scrollable subset.")

(defface my/tab-bar-index-active
  '((t :inherit tab-bar-tab :foreground "#bd93f9" :weight normal))
  "Face for the workspace number on the active tab.")

(defface my/tab-bar-index-inactive
  '((t :inherit tab-bar-tab-inactive :foreground "#6272a4"))
  "Face for the workspace number on inactive tabs.")

(defface my/tab-bar-separator
  '((t :inherit tab-bar :foreground "#373844"))
  "Face for the vertical divider between inactive tabs.")

(defface my/tab-bar-overflow
  '((t :inherit tab-bar-tab-inactive :foreground "#bd93f9" :weight semi-bold))
  "Face for clickable overflow indicators at the edges of the tab bar.")

(defface my/tab-bar-highlight
  '((t :inherit tab-bar-tab-inactive :background "#2f3241" :foreground "#f8f8f2"
       :box (:line-width (-1 . 2) :color "#2f3241")))
  "Face applied when hovering over a workspace tab or overflow button.")

(custom-set-faces!
  '(tab-bar
    :background "#1e2029" :foreground "#6272a4" :height 0.92
    :box (:line-width (-1 . 2) :color "#1e2029"))
  '(tab-bar-tab
    :background "#282a36" :foreground "#f8f8f2" :weight bold
    :overline "#bd93f9"
    :box (:line-width (-1 . 2) :color "#282a36"))
  '(tab-bar-tab-inactive
    :background "#1e2029" :foreground "#8b93b3" :weight normal
    :overline nil
    :box (:line-width (-1 . 2) :color "#1e2029")))

(defun my/tab-bar--workspace-label (name)
  "Display label for workspace NAME.
Uses the Godel task's `:title' when available, otherwise strips a
trailing 4-hex-digit slug suffix."
  (let ((task (and (fboundp 'godel-task-by-slug) (godel-task-by-slug name))))
    (cond
     ((and task (stringp (plist-get task :title))
           (not (string-empty-p (plist-get task :title))))
      (plist-get task :title))
     ((string-match "\\`\\(.+\\)-[0-9a-f]\\{4\\}\\'" name)
      (match-string 1 name))
     (t name))))

(defun my/tab-bar--truncate (str max-width)
  "Truncate STR to fit within MAX-WIDTH columns, appending \"…\" if shortened."
  (cond
   ((<= max-width 0) "")
   ((<= (string-width str) max-width) str)
   ((= max-width 1) "…")
   (t (truncate-string-to-width str max-width nil nil "…"))))

(defun my/tab-bar--water-fill (desired budget)
  "Allocate BUDGET columns across DESIRED widths, preserving shorter labels."
  (let ((total (apply #'+ desired)))
    (cond
     ((null desired) nil)
     ((<= budget 0) (make-list (length desired) 0))
     ((<= total budget) (copy-sequence desired))
     (t
      (let* ((sorted (sort (copy-sequence desired) #'<))
             (rem (length sorted))
             (left budget)
             (cap 0)
             (extra 0))
        (while (and sorted (<= (* (car sorted) rem) left))
          (setq left (- left (car sorted))
                rem (1- rem)
                sorted (cdr sorted)))
        (when (> rem 0)
          (setq cap (/ left rem)
                extra (% left rem)))
        (mapcar (lambda (d)
                  (if (<= d cap)
                      d
                    (+ cap (if (> extra 0)
                               (progn (setq extra (1- extra)) 1)
                             0))))
                desired))))))

(defun my/tab-bar--overflow-badge (hidden-items)
  "Return the highest-priority actionable badge (● or ✓) among HIDDEN-ITEMS."
  (or (cl-loop for item in hidden-items
               for b = (plist-get item :badge)
               when (string= b "●") return b)
      (cl-loop for item in hidden-items
               for b = (plist-get item :badge)
               when (string= b "✓") return b)
      ""))

(defun my/tab-bar--overflow-width (side hidden-items)
  "Display width of the overflow indicator for SIDE (`left' or `right')."
  (let* ((count (length hidden-items))
         (badge (my/tab-bar--overflow-badge hidden-items))
         (badge-part (if (> (length badge) 0) (concat " " badge) "")))
    (string-width
     (if (eq side 'left)
         (format " ‹ +%d%s " count badge-part)
       (format " +%d%s › " count badge-part)))))

(defun my/tab-bar--render-overflow (side hidden-items)
  "Render clickable overflow indicator for SIDE (`left' or `right')."
  (let* ((count (length hidden-items))
         (badge (my/tab-bar--overflow-badge hidden-items))
         (badge-part (if (> (length badge) 0) (concat " " badge) ""))
         (target (plist-get (if (eq side 'left)
                                (car (last hidden-items))
                              (car hidden-items))
                            :name))
         (text (if (eq side 'left)
                   (format " ‹ +%d%s " count badge-part)
                 (format " +%d%s › " count badge-part)))
         (tooltip (format "Hidden workspaces to the %s (click to switch to %s):\n%s"
                          (if (eq side 'left) "left" "right")
                          target
                          (mapconcat (lambda (it)
                                       (format "%d %s" (plist-get it :index) (plist-get it :name)))
                                     hidden-items "\n")))
         (keymap (let ((m (make-sparse-keymap)))
                   (define-key m [tab-bar mouse-1]
                     (lambda (_e) (interactive "e") (persp-switch target)))
                   m)))
    (setq text (propertize text
                           'face 'my/tab-bar-overflow
                           'mouse-face 'my/tab-bar-highlight
                           'help-echo tooltip
                           'keymap keymap))
    (when-let* ((bface (and (> (length badge) 0) (get-text-property 0 'face badge)))
                (pos (string-search badge text)))
      (add-face-text-property pos (+ pos (length badge)) bface nil text))
    text))

(defun my/tab-bar--render-tab (item label-width)
  "Render a single workspace tab for ITEM with its label capped at LABEL-WIDTH."
  (let* ((idx (plist-get item :index))
         (name (plist-get item :name))
         (label (my/tab-bar--truncate (plist-get item :label) label-width))
         (badge (plist-get item :badge))
         (active (plist-get item :active))
         (tab-face (if active 'tab-bar-tab 'tab-bar-tab-inactive))
         (idx-face (if active 'my/tab-bar-index-active 'my/tab-bar-index-inactive))
         (idx-str (number-to-string idx))
         (has-badge (> (length badge) 0))
         (tooltip (if (string= label name)
                      (format "Switch to workspace %s" name)
                    (format "Switch to workspace %s\n(%s)" (plist-get item :label) name)))
         (keymap (let ((m (make-sparse-keymap)))
                   (define-key m [tab-bar mouse-1]
                     (lambda (_e) (interactive "e") (persp-switch name)))
                   m))
         ;; Invisible 0-width marker on the active tab so `equal' detects active
         ;; tab changes even though face properties are ignored by tab-bar redisplay.
         (marker (if active (propertize "." 'display "") ""))
         (parts (list
                 marker
                 (propertize " " 'face tab-face)
                 (propertize idx-str 'face idx-face)
                 (propertize (if (string-empty-p label) "" (concat " " label)) 'face tab-face)
                 (if has-badge
                     (let ((b (propertize (concat " " badge) 'face tab-face)))
                       (when-let* ((bface (get-text-property 0 'face badge)))
                         (add-face-text-property 1 (length b) bface nil b))
                       b)
                   "")
                 (propertize " " 'face tab-face)))
         (text (apply #'concat parts)))
    (add-text-properties 0 (length text)
                         (list 'mouse-face 'my/tab-bar-highlight
                               'help-echo tooltip
                               'keymap keymap)
                         text)
    text))

(defun my/tab-bar--compute-layout (items budget)
  "Compute visible slice and label widths for ITEMS within BUDGET columns.
Returns a plist (:start L :end R :widths VECTOR)."
  (let* ((n (length items))
         (active-pos (or (cl-position-if (lambda (it) (plist-get it :active)) items) 0))
         (active-item (nth active-pos items))
         (active-desired (min (string-width (plist-get active-item :label))
                              my/tab-bar-active-max-width))
         ;; Separator count for full list: 1 between adjacent inactive tabs.
         (full-seps (cl-loop for i from 0 below (1- n)
                             count (and (/= i active-pos) (/= (1+ i) active-pos))))
         (full-fixed (cl-loop for it in items sum (plist-get it :fixed-width)))
         (inactive-indices (cl-loop for i from 0 below n unless (= i active-pos) collect i))
         (inactive-desired (mapcar (lambda (i)
                                     (min (string-width (plist-get (nth i items) :label))
                                          my/tab-bar-inactive-max-width))
                                   inactive-indices))
         (avail-inactive (- budget full-fixed full-seps active-desired))
         (stage1-alloc (and (>= avail-inactive 0)
                            (my/tab-bar--water-fill inactive-desired avail-inactive)))
         (stage1-ok
          (or (= n 1)
              (and stage1-alloc
                   (cl-every (lambda (des alloc)
                               (if (< des my/tab-bar-min-label-width)
                                   (>= alloc des)
                                 (>= alloc my/tab-bar-min-label-width)))
                             inactive-desired stage1-alloc)))))
    (if stage1-ok
        (let ((widths (make-vector n 0)))
          (aset widths active-pos (max 1 (min active-desired
                                              (- budget full-fixed full-seps
                                                 (apply #'+ (or stage1-alloc '(0)))))))
          (cl-loop for i in inactive-indices
                   for w in stage1-alloc
                   do (aset widths i w))
          (list :start 0 :end (1- n) :widths widths))
      ;; Stage 2: scrollable subset centered on the active workspace.
      (let* ((widths (make-vector n 0))
             (left active-pos)
             (right active-pos))
        (dotimes (i n)
          (let ((cap (if (= i active-pos)
                         my/tab-bar-active-max-width
                       my/tab-bar-viewport-label-width)))
            (aset widths i (min (string-width (plist-get (nth i items) :label)) cap))))
        (cl-flet ((range-width (l r)
                    (let ((w 0))
                      (when (> l 0)
                        (setq w (+ w (my/tab-bar--overflow-width 'left (cl-subseq items 0 l))))
                        (unless (= l active-pos) (setq w (1+ w))))
                      (cl-loop for i from l to r do
                               (setq w (+ w (plist-get (nth i items) :fixed-width) (aref widths i)))
                               (when (and (< i r) (/= i active-pos) (/= (1+ i) active-pos))
                                 (setq w (1+ w))))
                      (when (< r (1- n))
                        (unless (= r active-pos) (setq w (1+ w)))
                        (setq w (+ w (my/tab-bar--overflow-width 'right (cl-subseq items (1+ r))))))
                      w)))
          (let ((expand-left t)
                (can-left (> left 0))
                (can-right (< right (1- n))))
            (while (or can-left can-right)
              (cond
               ((and expand-left can-left)
                (if (<= (range-width (1- left) right) budget)
                    (progn (setq left (1- left)
                                 can-left (> left 0)))
                  (setq can-left nil))
                (setq expand-left nil))
               (can-right
                (if (<= (range-width left (1+ right)) budget)
                    (progn (setq right (1+ right)
                                 can-right (< right (1- n))))
                  (setq can-right nil))
                (setq expand-left t))
               (can-left
                (if (<= (range-width (1- left) right) budget)
                    (progn (setq left (1- left)
                                 can-left (> left 0)))
                  (setq can-left nil))))))
          ;; Extreme narrow frame: shrink active tab so even 1 tab + overflow fits.
          (let ((excess (- (range-width left right) budget)))
            (when (> excess 0)
              (aset widths active-pos (max 1 (- (aref widths active-pos) excess))))))
        (list :start left :end right :widths widths)))))

(defun my/tab-bar-workspaces ()
  "Tab bar string showing persp-mode workspaces without wrapping."
  (when (and (bound-and-true-p persp-mode)
             (fboundp 'persp-names)
             (fboundp 'get-current-persp)
             (fboundp 'safe-persp-name))
    (let* ((current (safe-persp-name (get-current-persp)))
           (names (cl-remove persp-nil-name (persp-names) :test #'string=)))
      (when names
        (let* ((items
                (cl-loop for name in names
                         for idx from 1
                         for label = (my/tab-bar--workspace-label name)
                         for badge = (if (fboundp 'godel-workspace-badge)
                                         (godel-workspace-badge name)
                                       "")
                         for active = (string= name current)
                         for fixed = (+ 3
                                        (length (number-to-string idx))
                                        (if (> (length badge) 0)
                                            (1+ (string-width badge))
                                          0))
                         collect (list :index idx
                                       :name name
                                       :label label
                                       :badge badge
                                       :active active
                                       :fixed-width fixed)))
               (budget (max 20 (- (frame-width) 2)))
               (layout (my/tab-bar--compute-layout items budget))
               (start (plist-get layout :start))
               (end (plist-get layout :end))
               (widths (plist-get layout :widths))
               (n (length items))
               (sep (propertize "│" 'face 'my/tab-bar-separator))
               (parts nil))
          (when (> start 0)
            (push (my/tab-bar--render-overflow 'left (cl-subseq items 0 start)) parts)
            (unless (plist-get (nth start items) :active)
              (push sep parts)))
          (cl-loop for i from start to end
                   for it = (nth i items)
                   do (push (my/tab-bar--render-tab it (aref widths i)) parts)
                   when (and (< i end)
                             (not (plist-get it :active))
                             (not (plist-get (nth (1+ i) items) :active)))
                   do (push sep parts))
          (when (< end (1- n))
            (unless (plist-get (nth end items) :active)
              (push sep parts))
            (push (my/tab-bar--render-overflow 'right (cl-subseq items (1+ end))) parts))
          (apply #'concat (nreverse parts)))))))

(setq tab-bar-format '(my/tab-bar-workspaces)
      tab-bar-show t
      ;; Don't auto-resize: our labels are already sized by name length.
      tab-bar-auto-width nil)
(tab-bar-mode 1)

;; Force the tab bar to redraw when switching workspaces. Doom already adds
;; `+workspaces-load-tab-bar-data-h' to `persp-activated-functions'; we append
;; a redisplay nudge after it. (This var isn't a standard hook, so use add-to-list.)
(defun my/tab-bar-refresh (&rest _)
  (force-mode-line-update t))
(add-to-list 'persp-activated-functions #'my/tab-bar-refresh 'append)


;; (define-key evil-motion-state-map (kbd "C-e") nil)
;; (define-key smartparens-mode-map (kbd "C-e") #'sp-up-sexp)

;; Here are some additional functions/macros that could help you configure Doom:
;;
;; - `load!' for loading external *.el files relative to this one
;; - `use-package!' for configuring packages
;; - `after!' for running code after a package has loaded
;; - `add-load-path!' for adding directories to the `load-path', relative to
;;   this file. Emacs searches the `load-path' when you load packages with
;;   `require' or `use-package'.
;; - `map!' for binding new keys
;;
;; To get information about any of these functions/macros, move the cursor over
;; the highlighted symbol at press 'K' (non-evil users must press 'C-c c k').
;; This will open documentation for it, including demos of how they are used.
;;
;; You can also try 'gd' (or 'C-c c d') to jump to their definition and see how
;; they are implemented.
