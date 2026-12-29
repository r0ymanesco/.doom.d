;;; godel-board.el --- The godel board -*- lexical-binding: t -*-

;;; Commentary:
;; A magit-section buffer listing every task, grouped by repo (alphabetical)
;; and then by state.  The same mode draws two views: the full board
;; (`godel-board', SPC G a) and the compact sidebar (godel-sidebar.el,
;; SPC G o).  Both redraw themselves (debounced) whenever a task changes.
;; See PLAN.md, "Board" and "Sidebar".
;;
;;   RET  open the task's workspace     n  new task (chat or project)
;;   TAB  show details                  m  message the agent
;;   R    restart/resume (new model?)   x  tear down (keeps the branch)
;;   d    diff with comments (C)        v  review menu
;;   P    commit, push, open a PR       i  import a worktree
;;   gr   refresh
;;   q    quit (hides the sidebar)
;;
;; Opening a task shows Claude alone; `godel-board-magit' (SPC G g) opens
;; magit to its right.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'magit-section)
(require 'godel-task)
(require 'godel-models)
(require 'godel-agent)
(require 'godel-worktree)

(declare-function godel-new-task "godel-new" (&optional repo))
(declare-function godel-review-diff "godel-review" (task))
(declare-function godel-review-menu "godel-review" (&optional task))
(declare-function godel-ship "godel-ship" (task &optional draft))
(declare-function godel-reviewer-asking-since "godel-reviewer" (task))
(declare-function godel-ship-browse-pr "godel-ship" (task))
(declare-function godel-ship-pr-number "godel-ship" (task))
(declare-function godel-ship-drafting "godel-ship" (task))
(declare-function godel-ship-pr-state "godel-ship" (task))
(declare-function godel-import-worktree "godel-new" (&optional repo))
(declare-function godel-ship-check-merged "godel-ship" ())
(declare-function godel-new--read-model "godel-new" (prompt initial history))
(declare-function magit-status-setup-buffer "magit-status" (&optional directory))
(defvar magit-display-buffer-function)
(declare-function claude-code-ide--display-buffer-in-side-window "claude-code-ide" (buffer))
(defvar godel-new--harness)
(declare-function +workspace-switch "autoload/workspaces" (name &optional auto-create-p))
(declare-function +workspace-exists-p "autoload/workspaces" (name))
(declare-function +workspace-kill "autoload/workspaces" (workspace &optional inhibit-kill-p))
(declare-function evil-define-key* "evil-core" (state keymap key def &rest bindings))
(declare-function +workspace-current-name "autoload/workspaces" ())
(declare-function godel-sidebar-hide "godel-sidebar" ())
(declare-function godel-sidebar-sync "godel-sidebar" (&rest _))
(declare-function indent-bars-mode "indent-bars" (&optional arg))
(defvar +indent-guides-inhibit-functions)

(defconst godel-board-buffer-name "*godel*")
(defconst godel-sidebar-buffer-name "*godel-sidebar*")

(defcustom godel-sidebar-width 40
  "Width of the sidebar window, in columns."
  :group 'godel
  :type 'integer)

(defconst godel-board-groups
  '(("Needs attention" needs-attention model-mismatch)
    ("Working" working)
    ("Setting up" setting-up)
    ("Needs review" needs-review)
    ("Idle" idle)
    ("Stopped" stopped)
    ("Merged" merged))
  "Board groups in display order: (LABEL STATE...).")

(defconst godel-board-icons
  '((needs-attention . "●") (model-mismatch . "✗") (working . "◐")
    (setting-up . "…") (needs-review . "✓") (idle . "○") (stopped . "■") (merged . "◆")))

;; One face per state.  The colour is the foreground of the theme's ANSI
;; colour for that state (Doom themes map these to their palette), looked up
;; when drawing so it follows theme changes.  Only the foreground: the
;; `ansi-color-*' faces also set a background, which would turn text into
;; solid blocks.  Anything set on a `godel-state-*' face (e.g. with
;; `custom-set-faces!') takes priority over the theme colour.
(defface godel-state-needs-attention '((t :weight bold))
  "Tasks that need you (red)." :group 'godel)
(defface godel-state-model-mismatch '((t :weight bold))
  "Tasks that started on the wrong model (magenta)." :group 'godel)
(defface godel-state-working '((t))
  "Tasks the agent is working on (yellow)." :group 'godel)
(defface godel-state-setting-up '((t))
  "Tasks being set up: worktree, starting Claude (blue)." :group 'godel)
(defface godel-state-needs-review '((t))
  "Tasks ready for review (green)." :group 'godel)
(defface godel-state-idle '((t :inherit default))
  "Idle tasks (the normal text colour)." :group 'godel)
(defface godel-state-stopped '((t :inherit shadow))
  "Tasks whose session has ended (grey)." :group 'godel)
(defface godel-state-merged '((t))
  "Tasks whose PR has been merged (cyan)." :group 'godel)
(defface godel-board-dim '((t :inherit shadow)) "Secondary text." :group 'godel)

(defconst godel-board--state-colours
  '((needs-attention . red) (model-mismatch . magenta) (working . yellow)
    (setting-up . blue) (needs-review . green) (merged . cyan))
  "ANSI colour for each state; states not listed use their face only.")

(defun godel-board--state-face (state)
  "Face for STATE: its `godel-state-*' face, over the theme's ANSI colour."
  (let* ((state (or state 'idle))
         (face (intern (format "godel-state-%s" state)))
         (colour (alist-get state godel-board--state-colours))
         (fg (and colour (face-foreground (intern (format "ansi-color-%s" colour)) nil t))))
    (if fg (list face (list :foreground fg)) face)))

(defun godel-board--paint (string face)
  "STRING with FACE.  Uses `font-lock-face' too: font-lock (on in the
board) removes plain `face' properties when it fontifies."
  (propertize string 'face face 'font-lock-face face))

(defun godel-board--age (time)
  (if (not time) ""
    (let ((s (- (float-time) time)))
      (cond ((< s 60) (format "%ds" s))
            ((< s 3600) (format "%dm" (/ s 60)))
            ((< s 86400) (format "%dh" (/ s 3600)))
            (t (format "%dd" (/ s 86400)))))))

(defconst godel-board--model-width 25
  "Width of the board's model column: fits \"Pi · GPT-6.3 Astra/medium\".")

(defun godel-board--model-label (task)
  "TASK's harness, model and effort, e.g. \"CC · Sonnet/high\".
\"CC\" is Claude Code, \"Pi\" is Pi.  The effort is the one the session is
launched with: the task's, else `godel-default-effort'.  Not Diamond gets it
too (see PLAN.md), but not in Pi."
  (let ((m (godel-models-find (plist-get task :model)))
        (pi (godel-task-pi-p task)))
    (concat (if pi "Pi · " "CC · ")
            (if m (plist-get m :name) (or (plist-get task :model) "?"))
            (when (and m (not (and pi (godel-models-router-p m))))
              (concat "/" (or (plist-get task :effort) godel-default-effort))))))

(defun godel-board--repo-name (task)
  (file-name-nondirectory (directory-file-name (plist-get task :repo))))

;;;; Mode

(defvar-keymap godel-board-mode-map
  :parent magit-section-mode-map
  "RET" #'godel-board-visit
  "n" #'godel-board-new
  "m" #'godel-board-message
  "R" #'godel-board-restart
  "x" #'godel-board-teardown
  "d" #'godel-board-diff
  "v" #'godel-board-review
  "P p" '("ship, open PR" . godel-board-ship)
  "P d" '("ship, open draft PR" . godel-board-ship-draft)
  "i" #'godel-board-import
  "g p" #'godel-board-browse-pr
  "g r" #'godel-board-refresh
  "q" #'godel-board-quit)

(defun godel-board--inhibit-indent-guides-p ()
  "For Doom's `+indent-guides-inhibit-functions': no guides on the board."
  (derived-mode-p 'godel-board-mode))

(define-derived-mode godel-board-mode magit-section-mode "godel"
  "The godel board: every task, grouped by repo and state."
  (setq-local revert-buffer-function (lambda (&rest _) (godel-board-refresh)))
  (setq truncate-lines t)
  ;; Doom turns indent guides on after any major mode change unless one of
  ;; these functions says no; they'd draw bars down the sidebar.
  (when (boundp '+indent-guides-inhibit-functions)
    (add-hook '+indent-guides-inhibit-functions #'godel-board--inhibit-indent-guides-p)))

(with-eval-after-load 'evil
  (evil-define-key* '(normal motion) godel-board-mode-map
    (kbd "RET") #'godel-board-visit
    "n" #'godel-board-new
    "m" #'godel-board-message
    "R" #'godel-board-restart
    "x" #'godel-board-teardown
    "d" #'godel-board-diff
    "v" #'godel-board-review
    "Pp" '("ship, open PR" . godel-board-ship)
    "Pd" '("ship, open draft PR" . godel-board-ship-draft)
    "i" #'godel-board-import
    "gp" #'godel-board-browse-pr
    "gr" #'godel-board-refresh
    "q" #'godel-board-quit))

;;;; Rendering

(defvar-local godel-board--compact nil "Non-nil in the sidebar view.")
(defvar-local godel-board--expanded nil "IDs of tasks whose details are shown.")
(defvar-local godel-board--collapsed-repos nil "Repos whose sections are collapsed.")

(defun godel-board--state-rank (state)
  (or (cl-position-if (lambda (group) (memq state (cdr group))) godel-board-groups) 99))

(defun godel-board--by-repo (tasks)
  "Group TASKS by repo: ((REPO . TASKS) ...), repos sorted by name then path."
  (let (groups)
    (dolist (task tasks)
      (push task (alist-get (plist-get task :repo) groups nil nil #'equal)))
    (cl-sort (mapcar (lambda (g) (cons (car g) (nreverse (cdr g)))) groups)
             (lambda (a b)
               (let ((na (file-name-nondirectory (directory-file-name a)))
                     (nb (file-name-nondirectory (directory-file-name b))))
                 (if (string= na nb) (string< a b) (string< na nb))))
             :key #'car)))

(defconst godel-board--count-icons
  '(("●" godel-state-needs-attention needs-attention model-mismatch)
    ("◐" godel-state-working working setting-up)
    ("✓" godel-state-needs-review needs-review)
    ("○" godel-state-idle idle)
    ("■" godel-state-stopped stopped)
    ("◆" godel-state-merged merged)))

(defun godel-board--counts (tasks)
  "Counts per state for TASKS, like \"●1 ◐2 ✓1\"."
  (mapconcat #'identity
             (delq nil (mapcar (lambda (c)
                                 (let ((n (cl-count-if (lambda (task) (memq (plist-get task :state)
                                                                          (cddr c)))
                                                       tasks)))
                                   (when (> n 0)
                                     (godel-board--paint (format "%s%d" (car c) n) (cadr c)))))
                               godel-board--count-icons))
             " "))

(defun godel-board--current-task-id ()
  "ID of the task whose workspace is current, if any."
  (when (fboundp '+workspace-current-name)
    (plist-get (godel-task-by-slug (ignore-errors (+workspace-current-name))) :id)))

(defun godel-board--pr-face (task)
  "Face for TASK's PR marker: green while open, grey while a draft, cyan
once merged, red if closed without merging."
  (godel-board--state-face (pcase (godel-ship-pr-state task)
                             ('merged 'merged)
                             ('closed 'needs-attention)
                             (_ (if (plist-get task :pr-draft) 'stopped 'needs-review)))))

(defun godel-board--icon (task)
  (let ((state (plist-get task :state)))
    (godel-board--paint (alist-get state godel-board-icons "?") (godel-board--state-face state))))

(defun godel-board--details (task indent)
  (let ((width (if godel-board--compact (- godel-sidebar-width indent 2) 1000)))
    (dolist (row `(("id" ,(plist-get task :id))
                   ("branch" ,(when-let* ((branch (plist-get task :branch)))
                                (format "%s (from %s)" branch (plist-get task :base))))
                   (,(if (godel-task-chat-p task) "folder" "worktree")
                    ,(abbreviate-file-name (plist-get task :worktree)))
                   ("model" ,(format "%s%s" (godel-board--model-label task)
                                     (if-let* ((a (plist-get task :model-actual)))
                                         (format "  (running %s)" a) "")))
                   ("changes" ,(plist-get task :diffstat))
                   ("PR" ,(when-let* ((url (plist-get task :pr-url)))
                            (concat url (pcase (godel-ship-pr-state task)
                                          ('merged "  (merged)")
                                          ('closed "  (closed without merging)")
                                          (_ (if (plist-get task :pr-draft) "  (draft)" "")))
                                    (if godel-board--compact "" "   gp opens it"))))
                   ("comments" ,(godel-board--comment-summary task))
                   ("review" ,(plist-get task :review-note))
                   ("last message" ,(plist-get task :last-message))
                   ("session" ,(if (godel-agent-live-p task) "running" "not running"))))
      (when (cadr row)
        (if godel-board--compact
            (insert (godel-board--paint (format "%s%s: " (make-string indent ?\s) (car row)) 'godel-board-dim)
                    (truncate-string-to-width (cadr row) (max 10 (- width (length (car row)))) nil nil "…")
                    "\n")
          (insert (godel-board--paint (format "%s%-13s" (make-string indent ?\s) (car row)) 'godel-board-dim)
                  (cadr row) "\n"))))))

(defun godel-board--comment-summary (task)
  "Like \"2 pending, 1 sent\", or nil if TASK has no review comments."
  (let ((counts nil))
    (dolist (c (plist-get task :comments))
      (cl-incf (alist-get (plist-get c :state) counts 0)))
    (when counts
      (mapconcat (lambda (st) (format "%d %s" (alist-get st counts) st))
                 (cl-remove-if-not (lambda (st) (alist-get st counts))
                                   '(pending sent addressed outdated))
                 ", "))))

(defun godel-board--review-badge (task)
  "(ICON TEXT FACE) for TASK's independent review, or nil if nothing to show.
A ship draft in progress (`godel-ship-drafting') shows instead.
Running: the elapsed time and what the reviewer is doing.  A walkthrough
waiting for its author's briefing shows the same, as \"asking the author\".
Findings waiting to be accepted or dropped: their count.  A finished review
with no findings, or a failed one: until the review list has been opened."
  (let ((status (plist-get task :review-status))
        (proposed (cl-count 'proposed (plist-get task :findings)
                            :key (lambda (f) (plist-get f :state))))
        (drafting (and (fboundp 'godel-ship-drafting) (godel-ship-drafting task)))
        (asking (and (fboundp 'godel-reviewer-asking-since) (godel-reviewer-asking-since task))))
    (cond
     (drafting
      (list "⟳" (concat "drafting the ship message " (godel-board--age drafting))
            (godel-board--state-face 'setting-up)))
     ((eq status 'running)
      (list "⟳" (concat "reviewing "
                        (godel-board--age (plist-get task :review-started))
                        (if-let* ((a (plist-get task :review-activity))) (concat " · " a) ""))
            (godel-board--state-face 'setting-up)))
     (asking
      (list "⟳" (concat "reviewing " (godel-board--age asking) " · asking the author")
            (godel-board--state-face 'setting-up)))
     ((> proposed 0)
      (list "◎" (format "%d finding%s" proposed (if (= proposed 1) "" "s"))
            (godel-board--state-face 'working)))
     ((plist-get task :review-seen) nil)
     ((eq status 'done) (list "◎" "no findings" (godel-board--state-face 'needs-review)))
     ((eq status 'failed) (list "✗" "review failed" (godel-board--state-face 'needs-attention))))))

(defun godel-board--insert-task (task)
  "Insert TASK as a full-board row."
  (let ((id (plist-get task :id))
        (face (godel-board--state-face (plist-get task :state))))
    (magit-insert-section (godel-task id (not (member id godel-board--expanded)))
      (magit-insert-heading
        (format (format "      %%s %%-32s %%-6s %%-%ds %%-50s %%s%%s" godel-board--model-width)
                (godel-board--icon task)
                (godel-board--paint (truncate-string-to-width (plist-get task :title) 32 nil nil "…")
                            'magit-section-secondary-heading)
                (if-let* ((n (and (fboundp 'godel-ship-pr-number) (godel-ship-pr-number task))))
                    (godel-board--paint (concat "#" n) (godel-board--pr-face task))
                  "")
                (truncate-string-to-width (godel-board--model-label task) godel-board--model-width
                                          nil nil "…")
                (godel-board--paint (truncate-string-to-width (or (plist-get task :last-event) "") 50 nil nil "…")
                            face)
                (if-let* ((badge (godel-board--review-badge task)))
                    (concat (godel-board--paint
                             (truncate-string-to-width (concat (car badge) " " (cadr badge)) 40 nil ?\s "…")
                             (nth 2 badge))
                            " ")
                  "")
                (godel-board--paint (godel-board--age (or (plist-get task :updated) (plist-get task :created)))
                            'godel-board-dim)))
      (godel-board--details task 8))))

(defun godel-board--insert-task-compact (task current)
  "Insert TASK as a sidebar row; CURRENT is the ID of the task you're in."
  (let* ((id (plist-get task :id))
         (state (plist-get task :state))
         (age (godel-board--age (or (plist-get task :updated) (plist-get task :created))))
         (badge (godel-board--review-badge task))
         (pr (and (fboundp 'godel-ship-pr-number) (godel-ship-pr-number task)))
         ;; Marker, icon and spaces take 4 columns, the age plus a space
         ;; more, a review badge 2, a PR icon 2, and magit adds "…" after a
         ;; collapsed row; keep a margin.
         (title-width (max 8 (- godel-sidebar-width 4 (length age) 1 3
                                (if badge 2 0) (if pr 2 0))))
         (attention (memq state '(needs-attention model-mismatch))))
    (magit-insert-section (godel-task id (not (member id godel-board--expanded)))
      (magit-insert-heading
        (concat (if (equal id current) (godel-board--paint "▶" 'godel-state-working) " ")
                (godel-board--icon task) " "
                (godel-board--paint (truncate-string-to-width (plist-get task :title) title-width nil ?\s "…")
                            (if (equal id current) 'magit-section-highlight
                                    'magit-section-secondary-heading))
                (if badge (concat " " (godel-board--paint (car badge) (nth 2 badge))) "")
                (if pr (concat " " (godel-board--paint "⇡" (godel-board--pr-face task))) "")
                " " (godel-board--paint age 'godel-board-dim)
                (when attention
                  (concat "\n    "
                          (godel-board--paint (truncate-string-to-width (or (plist-get task :last-event) "")
                                                                (- godel-sidebar-width 8) nil nil "…")
                                      'godel-state-needs-attention)))))
      (godel-board--details task 4))))

(defun godel-board--insert-header (tasks repos)
  (if godel-board--compact
      (insert (godel-board--paint " godel" 'magit-section-heading)
              "  " (godel-board--counts tasks) "\n")
    (insert (godel-board--paint (format "godel · %d task%s in %d repo%s"
                                (length tasks) (if (= 1 (length tasks)) "" "s")
                                (length repos) (if (= 1 (length repos)) "" "s"))
                        'magit-section-heading)
            (godel-board--paint "      n new · RET open · m message · R restart · x tear down · P p/d ship (PR/draft) · gp open PR · gr refresh\n\n"
                        'godel-board-dim))))

(defun godel-board--render ()
  (let* ((inhibit-read-only t)
         (tasks (godel-task-all))
         (repos (godel-board--by-repo tasks))
         (current (and godel-board--compact (godel-board--current-task-id))))
    (erase-buffer)
    (magit-insert-section (godel-root)
      (godel-board--insert-header tasks repos)
      (when (null tasks)
        (insert (if godel-board--compact " No tasks.  n creates one.\n"
                  "  No tasks yet.  Press n to create one.\n")))
      (pcase-dolist (`(,repo . ,rtasks) repos)
        (magit-insert-section (godel-repo repo (member repo godel-board--collapsed-repos))
          (let ((name (file-name-nondirectory (directory-file-name repo))))
            (magit-insert-heading
              (if godel-board--compact
                  (godel-board--paint name 'magit-section-heading)
                (concat (godel-board--paint name 'magit-section-heading) "  "
                        (godel-board--paint (abbreviate-file-name (directory-file-name repo))
                                    'godel-board-dim)
                        "    " (godel-board--counts rtasks)))))
          (if godel-board--compact
              (dolist (task (cl-stable-sort (copy-sequence rtasks) #'<
                                            :key (lambda (task) (godel-board--state-rank
                                                                 (plist-get task :state)))))
                (godel-board--insert-task-compact task current))
            (pcase-dolist (`(,label . ,states) godel-board-groups)
              (let ((group (cl-remove-if-not (lambda (task) (memq (plist-get task :state) states))
                                             rtasks)))
                (when group
                  (magit-insert-section (godel-group (cons repo (car states)))
                    (magit-insert-heading (format "    %s (%d)" label (length group)))
                    (mapc #'godel-board--insert-task group)))))
            (insert "\n")))))
    ;; magit-insert-section only records HIDE; apply it (magit's own buffers
    ;; do this during their refresh).
    (magit-map-sections (lambda (s) (when (oref s hidden) (magit-section-hide s))))))

(defun godel-board--task-id-at-point ()
  (magit-section-value-if 'godel-task))

(defun godel-board--repo-at-point ()
  "Repo of the task or repo heading at point, if any (nil on the chats)."
  (let ((repo (or (when-let* ((id (godel-board--task-id-at-point)))
                    (plist-get (godel-task-get id) :repo))
                  (magit-section-value-if 'godel-repo)
                  (car-safe (magit-section-value-if 'godel-group)))))
    (unless (godel-task-chat-root-p repo) repo)))

(defun godel-board--remember-visibility ()
  (let (expanded collapsed)
    (when magit-root-section
      (magit-map-sections
       (lambda (s)
         (pcase (oref s type)
           ('godel-task (unless (oref s hidden) (push (oref s value) expanded)))
           ('godel-repo (when (oref s hidden) (push (oref s value) collapsed)))))))
    (setq godel-board--expanded expanded
          godel-board--collapsed-repos collapsed)))

(defun godel-board--refresh-buffer (buffer)
  "Redraw BUFFER, keeping point on the same task or repo."
  (with-current-buffer buffer
    (let* ((section (magit-current-section))
           (type (and section (oref section type)))
           (value (and section (oref section value)))
           (line (line-number-at-pos))
           (windows (get-buffer-window-list buffer nil t)))
      (godel-board--remember-visibility)
      (godel-board--render)
      (goto-char (point-min))
      (or (and (memq type '(godel-task godel-repo))
               (cl-block found
                 (magit-map-sections
                  (lambda (s)
                    (when (and (eq (oref s type) type) (equal (oref s value) value))
                      (goto-char (oref s start))
                      (cl-return-from found t))))))
          (forward-line (1- line)))
      (dolist (w windows) (set-window-point w (point))))))

(defun godel-board-refresh ()
  "Redraw the board and the sidebar.
Interactively (gr), also ask GitHub about the tasks' PRs; the board
redraws again as their states come in."
  (interactive)
  (when (and (called-interactively-p 'any) (fboundp 'godel-ship-check-merged))
    (godel-ship-check-merged))
  (dolist (name (list godel-board-buffer-name godel-sidebar-buffer-name))
    (when-let* ((buffer (get-buffer name)))
      (godel-board--refresh-buffer buffer))))

(defvar godel-board--timer nil)

(defun godel-board--schedule (&rest _)
  "Redraw the board and sidebar soon (debounced), if either exists."
  (when (and (or (get-buffer godel-board-buffer-name) (get-buffer godel-sidebar-buffer-name))
             (not godel-board--timer))
    (setq godel-board--timer
          (run-with-timer 0.2 nil (lambda ()
                                    (setq godel-board--timer nil)
                                    (godel-board-refresh))))))

(defun godel-board-buffer (&optional compact)
  "Return the board buffer (or with COMPACT, the sidebar's), drawn."
  (godel-task-load-all)
  (let ((buffer (get-buffer-create (if compact godel-sidebar-buffer-name godel-board-buffer-name))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'godel-board-mode) (godel-board-mode))
      (when (bound-and-true-p indent-bars-mode) (indent-bars-mode -1))
      (setq godel-board--compact compact)
      (godel-board--refresh-buffer buffer))
    buffer))

(defcustom godel-board-workspace "Godel"
  "Name of the Doom workspace that holds the board."
  :group 'godel
  :type 'string)

;;;###autoload
(defun godel-board ()
  "Show the board in its own workspace (`godel-board-workspace').
The workspace is created on first use; afterwards this switches back to
it.  Without Doom workspaces, the board opens in the selected window."
  (interactive)
  (when (fboundp 'godel-ship-check-merged) (godel-ship-check-merged))
  (let ((buffer (godel-board-buffer)))
    (if (not (fboundp '+workspace-switch))
        (switch-to-buffer buffer)
      (+workspace-switch godel-board-workspace t)
      (if-let* ((window (get-buffer-window buffer)))
          (select-window window)
        (godel-board--select-content-window)
        (delete-other-windows)
        (switch-to-buffer buffer)))))

;;;; Commands

(defun godel-board--task ()
  (or (godel-task-get (godel-board--task-id-at-point))
      (user-error "godel: no task at point")))

(defun godel-board-new ()
  "Create a chat, or a task in the repo at point (task or repo heading)."
  (interactive)
  (godel-new-task (godel-board--repo-at-point)))

(defun godel-board-quit ()
  "Quit the board; in the sidebar, hide it (everywhere, until SPC G o)."
  (interactive)
  (if godel-board--compact (godel-sidebar-hide) (quit-window)))

(defun godel-board--select-content-window ()
  "Select a live window in the main area, preferring one not showing Claude.
From the sidebar the selected window is a side window, which can't be made
the only window, and the main window is internal once Claude and magit sit
side by side.  The window is undedicated, so what's shown next can replace it."
  (let ((window (godel-agent-content-window)))
    (set-window-dedicated-p window nil)
    (select-window window)))

(defun godel-board--show-beside-claude (show)
  "Call SHOW, which displays a buffer in the selected window, beside Claude.
That window is the one in the main area that isn't Claude's.  If Claude has
the area to itself, one is opened to its right, so the conversation is never
replaced; quitting the buffer SHOW displayed closes it again, and it isn't
left behind if SHOW fails."
  (if (godel-agent-content-window t)
      (progn (godel-board--select-content-window)
             (funcall show))
    (let ((origin (selected-window))
          (window (godel-agent-split-content-window))
          (shown nil))
      (select-window window)
      (unwind-protect
          (progn (funcall show) (setq shown t))
        (unless shown
          (when (window-live-p window) (delete-window window))
          (select-window origin)))
      (godel-agent-content-window-opened window origin))))

(defun godel-board--workspace-task ()
  "The task you're in: the workspace's, or without workspaces, the directory's."
  (if (fboundp '+workspace-current-name)
      (godel-task-get (godel-board--current-task-id))
    (godel-task-by-directory default-directory)))

(defun godel-board-pi-session ()
  "The running Pi session of the task you're in, or nil (e.g. if it's Claude's)."
  (when-let* ((task (godel-board--workspace-task))
              ((godel-task-pi-p task))
              ((godel-agent-live-p task)))
    (godel-agent-buffer task)))

;;;###autoload
(defun godel-board-magit ()
  "Open magit-status for the task you're in, to the right of Claude."
  (interactive)
  (let* ((task (or (godel-board--workspace-task) (user-error "godel: not in a task's workspace")))
         (worktree (plist-get task :worktree)))
    (godel-task-require-repo task)
    (unless (file-directory-p worktree)
      (user-error "godel: %s's worktree is gone" (plist-get task :id)))
    (require 'magit)
    (godel-board--show-beside-claude
     (lambda ()
       ;; In that window even if it shows a diff, which Doom would split.
       (let ((magit-display-buffer-function
              (lambda (buffer)
                (display-buffer buffer '((display-buffer-reuse-window
                                          display-buffer-same-window))))))
         (magit-status-setup-buffer worktree))))))

(defun godel-board-visit ()
  "Open the task's workspace, with Claude in the whole main area.
Magit stays hidden until you open it (`godel-board-magit').  While the
session is being resumed, or if there is none, the task's files are shown."
  (interactive)
  (let* ((task (godel-board--task))
         (worktree (plist-get task :worktree))
         (buffer (godel-agent-buffer task)))
    (when (fboundp '+workspace-switch)
      (+workspace-switch (plist-get task :slug) t))
    (godel-board--select-content-window)
    (delete-other-windows)
    ;; Claude takes this window over when it's shown, unless you've opened
    ;; something else in it by then (see config.el's Claude layout).
    (dired (if (file-directory-p worktree) worktree (plist-get task :repo)))
    ;; Re-read: switching workspace and opening the folder can run timers, and
    ;; one of them may already have started resuming this task.
    (setq task (godel-task-get (plist-get task :id))
          buffer (godel-agent-buffer task))
    (cond (buffer (godel-board--display-session buffer t))
          ((godel-agent-starting-p task)
           (godel-board--show-session task t))
          ((godel-agent-resumable-p task)
           (message "godel: resuming %s's %s session" (plist-get task :id)
                    (godel-models-harness-name (godel-task-harness task)))
           (godel-board--show-session task t))
          (t (message "godel: no session to resume; R on the board starts one")))
    (when (fboundp 'godel-sidebar-sync) (godel-sidebar-sync))))

(defun godel-board--display-session (buffer select)
  "Show the session BUFFER beside the sidebar; with SELECT, select it."
  (when (fboundp 'claude-code-ide--display-buffer-in-side-window)
    (let ((window (or (get-buffer-window buffer)
                      (claude-code-ide--display-buffer-in-side-window buffer))))
      (when (and select window) (select-window window))
      window)))

(defun godel-board--in-workspace-p (task)
  "Non-nil if TASK's workspace is current (or there are no workspaces)."
  (or (not (fboundp '+workspace-current-name))
      (equal (ignore-errors (+workspace-current-name)) (plist-get task :slug))))

(defun godel-board--show-session (task &optional select)
  "Resume TASK's session if needed and show it, if you're still in its workspace."
  (godel-agent-ensure-session
   task (lambda (buffer)
          (when (and buffer (godel-board--in-workspace-p task))
            (godel-board--display-session buffer select)))))

(defun godel-board-on-workspace-activated (&rest _)
  "After a workspace switch: resume the task's session if it isn't running.
Sessions end with Emacs, so this brings a task back however you reach its
workspace."
  (run-with-timer
   0 nil
   (lambda ()
     (when-let* ((task (and (fboundp '+workspace-current-name)
                            (godel-task-by-slug (ignore-errors (+workspace-current-name))))))
       (when (godel-agent-resumable-p task)
         (godel-board--show-session task))))))

(defun godel-board-diff ()
  "Show the task's changes against its base branch, with comments."
  (interactive)
  (require 'godel-review)
  (let ((task (godel-board--task)))
    (if godel-board--compact
        (godel-board--show-beside-claude (lambda () (godel-review-diff task)))
      (godel-review-diff task))))

(defun godel-board-review ()
  "Open the review menu for the task at point."
  (interactive)
  (require 'godel-review)
  (godel-review-menu (godel-board--task)))

(defun godel-board-ship ()
  "Commit, push and open a PR for the task at point (author-drafted)."
  (interactive)
  (require 'godel-ship)
  (godel-ship (godel-board--task)))

(defun godel-board-ship-draft ()
  "Commit, push and open a draft PR for the task at point (author-drafted)."
  (interactive)
  (require 'godel-ship)
  (godel-ship (godel-board--task) t))

(defun godel-board-browse-pr ()
  "Open the pull request of the task at point in the browser."
  (interactive)
  (require 'godel-ship)
  (godel-ship-browse-pr (godel-board--task)))

(defun godel-board-import ()
  "Make an existing worktree of the repo at point (or this repo) a task."
  (interactive)
  (require 'godel-new)
  (godel-import-worktree (godel-board--repo-at-point)))

(defun godel-board-message ()
  "Send a message to the task's agent."
  (interactive)
  (let ((task (godel-board--task)))
    (godel-agent-send task (read-string (format "Message %s: " (plist-get task :id))))))

(defun godel-board-restart ()
  "Restart the task's session, resuming the conversation.
Asks for the model and effort, defaulting to the current ones.  A
conversation can't move between Claude and Pi, so only the models of the
task's harness are offered, unless there is no conversation yet."
  (interactive)
  (require 'godel-new)
  (when (godel-agent-starting-p (godel-board--task))
    (user-error "godel: %s is still starting; wait for it, then R"
                (plist-get (godel-board--task) :id)))
  (let* ((task (godel-board--task))
         (id (plist-get task :id))
         (godel-default-model (plist-get task :model))
         (godel-new--harness (if (godel-task-has-conversation-p task) (godel-task-harness task) 'any))
         (model (godel-new--read-model "Model: " nil nil))
         (entry (godel-models-find model))
         (current (or (plist-get task :effort) godel-default-effort))
         (effort (if (and (eq (plist-get entry :harness) 'pi) (godel-models-router-p entry))
                     current            ; not used
                   (completing-read "Effort: " (godel-models-efforts entry) nil t nil nil current)))
         ;; Resume if the conversation was saved; reusing the ID for a fresh
         ;; start would be rejected.  A session stopped before its first
         ;; message has no conversation, and resuming it would fail.
         (resume (godel-task-has-conversation-p task)))
    (when (or (not (godel-agent-live-p task))
              (y-or-n-p (format "Stop %s's running session and restart it? " id)))
      (godel-agent-stop task)
      (godel-task-update id :model model :effort effort :harness (godel-models-harness model))
      ;; Let claude-code-ide finish cleaning up the old session first.
      (run-with-timer 0.5 nil (lambda () (godel-agent-start (godel-task-get id) resume))))))

(defun godel-board-teardown ()
  "Stop the session, remove the worktree and forget the task.
The branch is kept.  A chat's folder is deleted with everything in it."
  (interactive)
  (let* ((task (godel-board--task))
         (id (plist-get task :id))
         (folder (plist-get task :worktree)))
    (if (godel-task-chat-p task)
        (when (y-or-n-p
               (format "Tear down %s?%s " id
                       (if (or (not (file-directory-p folder)) (directory-empty-p folder)) ""
                         (format " The files in %s will be LOST." (abbreviate-file-name folder)))))
          (godel-board--teardown task))
      (godel-worktree-check
       task
       (lambda (counts)
         (when (y-or-n-p
                (format "Tear down %s?%s The branch %s is kept. "
                        id
                        (if (> (car counts) 0)
                            (format " %d uncommitted file(s) will be LOST." (car counts))
                          "")
                        (concat (plist-get task :branch)
                                (if (> (cdr counts) 0)
                                    (format " (%d unpushed commit(s))" (cdr counts)) ""))))
           (godel-board--teardown task)))))))

(defun godel-board--teardown (task)
  "Tear TASK down, without asking."
  (let ((id (plist-get task :id)))
    (godel-agent-stop task)
    (when (and (fboundp '+workspace-exists-p) (+workspace-exists-p (plist-get task :slug)))
      (+workspace-kill (plist-get task :slug)))
    (godel-task-update id :state 'setting-up :last-event "tearing down")
    (godel-worktree-remove
     task (lambda (err)
            (if err
                (godel-task-update id :state 'stopped :last-event err)
              (godel-task-delete id)
              (message "godel: %s torn down%s" id
                       (if-let* ((branch (plist-get task :branch)))
                           (format "; branch %s kept" branch) "")))))))

(add-hook 'godel-event-functions #'godel-board--schedule)

(provide 'godel-board)
;;; godel-board.el ends here
