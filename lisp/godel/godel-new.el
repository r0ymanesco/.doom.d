;;; godel-new.el --- Creating godel tasks -*- lexical-binding: t -*-

;;; Commentary:
;; `godel-new-task' asks for a chat (no repository) or a project task (a
;; worktree of a repository).  Either opens a transient to choose base branch
;; (projects only), harness (Claude or Pi), model, effort and permission mode,
;; then a compose buffer
;; (or the minibuffer) for the prompt.  Submitting creates the task and runs,
;; asynchronously:
;; worktree + setup script (or the chat's folder) -> proxy guard -> launch ->
;; prompt.
;; See PLAN.md, "New task".

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'transient)
(require 'godel-task)
(require 'godel-models)
(require 'godel-worktree)
(require 'godel-agent)
(require 'godel-compose)
(require 'godel-status)

(defvar godel-new--repo nil
  "Repo the open new-task transient is for (for a chat, `godel-task-chat-root').")

(defvar godel-new--harness 'claude
  "Harness whose models are offered: `claude', `pi', or `any' for both.
In the open new-task transient, the harness of the new task.")

(defun godel-new--pi-p ()
  "Non-nil if the open new-task transient is for a Pi task."
  (eq godel-new--harness 'pi))

(defun godel-new--chat-p ()
  "Non-nil if the open new-task transient is for a chat."
  (godel-task-chat-root-p godel-new--repo))

;;;; Readers

(defun godel-new--model-label (m)
  "Model entry M as a line of the list; says \"Pi\" where both kinds are listed."
  (format "%-22s %s"
          (if (eq godel-new--harness 'any) (godel-models-label m) (plist-get m :name))
          (plist-get m :description)))

(defun godel-new--models ()
  "The models to offer for `godel-new--harness'."
  (if (eq godel-new--harness 'any)
      (append (godel-models-for 'claude) (when (godel-pi-installed-p) (godel-models-for 'pi)))
    (godel-models-for godel-new--harness)))

(defun godel-new--read-model (prompt _initial _history)
  "Read a model value, showing names and descriptions like /model.
The default is `godel-default-model' if it is one of those offered."
  (let* ((models (godel-new--models))
         (choices (mapcar (lambda (m) (cons (godel-new--model-label m) m)) models))
         (default (cl-some (lambda (value)
                             (cl-find value models
                                      :key (lambda (m) (plist-get m :value)) :test #'equal))
                           (list godel-default-model (godel-models-default godel-new--harness))))
         (pick (completing-read prompt (mapcar #'car choices) nil t nil nil
                                (and default (godel-new--model-label default)))))
    (plist-get (cdr (assoc pick choices)) :value)))

(defun godel-new--current-model ()
  (let ((default (godel-models-default godel-new--harness)))
    (or (godel-models-find (or (transient-arg-value "--model=" (transient-get-value)) default))
        (godel-models-find default))))

(defun godel-new--read-effort (prompt _initial _history)
  (completing-read prompt (godel-models-efforts (godel-new--current-model))
                   nil t nil nil godel-default-effort))

(defun godel-new--branches (repo)
  (let ((default-directory repo))
    (process-lines "git" "for-each-ref" "--format=%(refname:short)" "refs/heads/")))

(defun godel-new--read-base (prompt _initial _history)
  (completing-read prompt (godel-new--branches godel-new--repo) nil t))

(defun godel-new--default-base (repo)
  (or (godel-task--git repo "symbolic-ref" "--short" "HEAD") "HEAD"))

;;;; Transient

(defun godel-new--default-args (&optional base)
  "The menu's starting arguments for the current harness, with BASE if given."
  (append (when base (list (concat "--base=" base)))
          (list (concat "--model=" (godel-models-default godel-new--harness))
                (concat "--effort=" godel-default-effort))))

(defun godel-new-switch-harness ()
  "Switch the open new-task menu between Claude and Pi.
The model goes back to the harness's default; the base branch stays."
  (interactive)
  (unless (or (godel-new--pi-p) (godel-pi-installed-p))
    (user-error "godel: Pi isn't installed (see \"Pi\" in the manual)"))
  (let ((base (transient-arg-value "--base=" (transient-args 'godel-new-task-menu))))
    (setq godel-new--harness (if (godel-new--pi-p) 'claude 'pi))
    (transient-setup 'godel-new-task-menu nil nil :value (godel-new--default-args base))))

(transient-define-prefix godel-new-task-menu ()
  "Create a godel task."
  :value (lambda ()
           (godel-new--default-args (unless (godel-new--chat-p)
                                      (godel-new--default-base godel-new--repo))))
  [:description
   (lambda () (if (godel-new--chat-p) "New chat"
                (format "New task in %s" (abbreviate-file-name godel-new--repo))))
   ("-b" "base branch" "--base=" :reader godel-new--read-base :always-read t
    :if-not godel-new--chat-p)
   ("h" godel-new-switch-harness :transient nil
    :description (lambda ()
                   (if (godel-new--pi-p)
                       "harness: Pi (runs every tool without asking)"
                     "harness: Claude")))
   ("-m" "model" "--model=" :reader godel-new--read-model :always-read t)
   ;; Every Claude model gets it, Not Diamond too (see PLAN.md); in Pi, Not
   ;; Diamond doesn't (`godel-pi-launch').
   ("-e" "effort" "--effort=" :reader godel-new--read-effort :always-read t)
   ("-p" "permission mode" "--permission-mode="
    :choices ("default" "acceptEdits" "plan" "auto") :if-not godel-new--pi-p)
   ("-p" "read-only" "--permission-mode=plan" :if godel-new--pi-p)]
  ["Prompt"
   ("c" "compose" godel-new-task-compose)
   ("RET" "quick (minibuffer)" godel-new-task-quick)])

(defvar godel-new--project nil
  "Repo a project task gets from the open chat-or-project menu, or nil.")

(transient-define-prefix godel-new-kind-menu ()
  "Choose between a chat and a project task."
  ["New task"
   ("c" "chat (no repository)" godel-new-chat)
   ("p" "project" (lambda () (interactive) (godel-new-project-task godel-new--project)))])

;;;###autoload
(defun godel-new-task (&optional repo)
  "Create a task: a chat, or a task in a repository.
REPO is the repository to use for the latter; see `godel-new-project-task'."
  (interactive)
  (setq godel-new--project repo)
  (transient-setup 'godel-new-kind-menu))

(defun godel-new-chat ()
  "Create a chat: an agent session in a new folder, without a repository."
  (interactive)
  (setq godel-new--repo (godel-task-chat-root)
        godel-new--harness godel-default-harness)
  (transient-setup 'godel-new-task-menu))

(defun godel-new-project-task (&optional repo)
  "Create a task in REPO (default: the repo at `default-directory', or ask)."
  (interactive)
  (setq godel-new--repo
        (or repo
            (godel-task-repo-root default-directory)
            (godel-task-repo-root (read-directory-name "godel: repository: "))
            (user-error "godel: not a git repository"))
        godel-new--harness godel-default-harness)
  (transient-setup 'godel-new-task-menu))

(defun godel-new--args ()
  (let* ((args (transient-args 'godel-new-task-menu))
         (model (or (transient-arg-value "--model=" args)
                    (godel-models-default godel-new--harness))))
    (append (list :base (transient-arg-value "--base=" args)
                  :model model
                  :effort (transient-arg-value "--effort=" args)
                  :permission-mode (or (transient-arg-value "--permission-mode=" args)
                                       godel-default-permission-mode))
            (when (eq (godel-models-harness model) 'pi) (list :harness 'pi)))))

(defun godel-new-task-compose ()
  "Write the prompt in a compose buffer.  The first line is the title."
  (interactive)
  (let ((args (godel-new--args)) (repo godel-new--repo))
    (godel-compose repo 'task
                   (format "New %s (%s) · first line = title"
                           (if (godel-task-chat-root-p repo) "chat" "task")
                           (godel-models-label (godel-models-find (plist-get args :model))))
                   (lambda (text) (godel-new--create repo args text)))))

(defun godel-new-task-quick ()
  "Read the prompt in the minibuffer."
  (interactive)
  (let ((args (godel-new--args)) (repo godel-new--repo))
    (godel-new--create repo args (read-string "godel prompt: "))))

;;;; Creating

(defun godel-new--uuid ()
  "A random (version 4) UUID."
  (format "%04x%04x-%04x-4%03x-%04x-%04x%04x%04x"
          (random #x10000) (random #x10000) (random #x10000) (random #x1000)
          (logior #x8000 (random #x4000))
          (random #x10000) (random #x10000) (random #x10000)))

(defun godel-new--split (text)
  "Split TEXT into (TITLE . PROMPT).  The first line is the title.
If there is nothing after it, the title is also the prompt."
  (let* ((lines (split-string (string-trim text) "\n"))
         (title (string-trim (string-remove-prefix "#" (car lines))))
         (rest (string-trim (string-join (cdr lines) "\n"))))
    (cons (if (> (length title) 60) (concat (substring title 0 59) "…") title)
          (if (string-empty-p rest) (string-trim (car lines)) rest))))

(defun godel-new--create (repo args text)
  "Create the task in REPO from transient ARGS and prompt TEXT, then start it."
  (when (string-empty-p (string-trim text)) (user-error "godel: empty prompt"))
  (pcase-let* ((`(,title . ,prompt) (godel-new--split text))
               (task (apply #'godel-task-create
                            :title title :repo repo
                            :session-id (godel-new--uuid)
                            :prompt prompt
                            :pending-prompt prompt
                            :last-event (if (godel-task-chat-root-p repo) "creating the chat's folder"
                                          "creating the worktree")
                            args))
               (id (plist-get task :id)))
    (message "godel: creating %s" id)
    (godel-worktree-create
     task
     (lambda (err)
       (if err
           (godel-task-update id :state 'stopped :last-event err)
         (godel-agent-start (godel-task-get id)))))
    task))

;;;; Importing an existing worktree

(defcustom godel-import-exclude-regexp "/\\.paradev\\(-[^/]*\\)?/"
  "Worktrees whose path matches this are never offered for import.
By default Paradev's worktrees, which godel stays separate from."
  :group 'godel
  :type 'regexp)

(defun godel-new--worktrees (repo)
  "REPO's worktrees as (PATH . BRANCH), main checkout and detached ones excluded."
  (let ((default-directory repo) entries path)
    (dolist (line (process-lines "git" "worktree" "list" "--porcelain"))
      (cond ((string-prefix-p "worktree " line) (setq path (substring line 9)))
            ((string-prefix-p "branch refs/heads/" line)
             (push (cons (file-name-as-directory path) (substring line 18)) entries))))
    (cl-remove-if (lambda (e) (equal (expand-file-name (car e)) (expand-file-name repo)))
                  (nreverse entries))))

(defun godel-new-importable-worktrees (repo)
  "REPO's worktrees that can become tasks: not already one, not excluded."
  (cl-remove-if (lambda (e)
                  (or (string-match-p godel-import-exclude-regexp (car e))
                      (cl-find (expand-file-name (car e)) (godel-task-all)
                               :key (lambda (task) (expand-file-name (plist-get task :worktree)))
                               :test #'equal)))
                (godel-new--worktrees repo)))

(defun godel-new-import (repo path branch base title)
  "Make a task of REPO's existing worktree at PATH (on BRANCH, from BASE)."
  (let* ((name (file-name-nondirectory (directory-file-name path)))
         (slug (if (or (godel-task-get name) (godel-task-by-slug name)) (godel-task-slug name) name))
         (task (godel-task-create :title title :repo repo :id slug :slug slug
                                  :worktree (file-name-as-directory (expand-file-name path))
                                  :branch branch :base base
                                  :model godel-default-model :effort godel-default-effort
                                  :session-id (godel-new--uuid)
                                  :state 'idle :last-event "imported; R starts a session")))
    (godel-status-check-changes
     (plist-get task :id)
     (lambda (changed stat)
       (when (godel-task-get (plist-get task :id))
         (godel-task-update (plist-get task :id) :state (if changed 'needs-review 'idle)
                            :diffstat stat))))
    task))

;;;###autoload
(defun godel-import-worktree (&optional repo)
  "Make an existing git worktree of REPO (default: this repo) a godel task."
  (interactive)
  (let* ((repo (or repo (godel-task-repo-root default-directory)
                   (godel-task-repo-root (read-directory-name "godel: repository: "))
                   (user-error "godel: not a git repository")))
         (_ (godel-task-load-repo repo))
         (candidates (or (godel-new-importable-worktrees repo)
                         (user-error "godel: no worktrees of %s to import" (abbreviate-file-name repo))))
         (labels (mapcar (lambda (e) (cons (format "%s  (%s)" (abbreviate-file-name (car e)) (cdr e)) e))
                         candidates))
         (pick (cdr (assoc (completing-read "Import worktree: " labels nil t) labels)))
         (base (completing-read "Base branch: " (godel-new--branches repo) nil t nil nil
                                (godel-new--default-base repo)))
         (title (read-string "Title: " (cdr pick))))
    (message "godel: imported %s" (plist-get (godel-new-import repo (car pick) (cdr pick) base title) :id))))

(provide 'godel-new)
;;; godel-new.el ends here
