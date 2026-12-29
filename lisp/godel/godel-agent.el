;;; godel-agent.el --- Agent sessions for godel tasks -*- lexical-binding: t -*-

;;; Commentary:
;; The agent backend.  A task's harness says which program runs its agent:
;; Claude Code, through claude-code-ide (ghostel terminal), or Pi
;; (godel-pi.el).  The functions here take a task and do the right thing for
;; its harness.  Every Claude launch:
;;   1. makes sure the notdiamond proxy is running cleanly (proxy guard),
;;   2. builds the environment and flags with `godel-models-launch-env'
;;      (the model is chosen with --model; pin variables removed),
;;   3. starts claude-code-ide in the task's worktree with godel's hooks,
;;   4. answers the trust dialog if Claude shows one (asking first),
;;   5. on SessionStart checks the model, then sends the pending prompt.
;; See PLAN.md, "Agent backend" and "Model and effort", and PI-PLAN.md.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'seq)
(require 'godel-task)
(require 'godel-models)
(require 'godel-pi)
(require 'godel-status)
(require 'godel-tui)

(declare-function claude-code-ide "claude-code-ide" ())
(declare-function ghostel-send-key "ghostel" (key-name &optional mods))
(declare-function ghostel-paste-string "ghostel" (string))
(declare-function server-running-p "server" (&optional name))
(defvar claude-code-ide-cli-path)
(defvar claude-code-ide-cli-extra-flags)
(defvar claude-code-ide-focus-on-open)
(defvar claude-code-ide-buffer-name-function)
(defvar ghostel--pid)
(defvar server-name)
(defvar server-socket-dir)

(defcustom godel-default-permission-mode nil
  "Permission mode for new tasks, or nil for Claude's own default."
  :group 'godel
  :type '(choice (const :tag "Claude's default" nil) string))

(defconst godel-agent--dir (file-name-directory (or load-file-name buffer-file-name)))

(defcustom godel-hook-program (expand-file-name "bin/godel-hook" godel-agent--dir)
  "Script Claude Code hooks call to report events to Emacs."
  :group 'godel
  :type 'file)

(defconst godel-agent-hook-events
  '("SessionStart" "UserPromptSubmit" "PreToolUse" "Notification" "Stop"
    "SessionEnd" "PreModelSwitch")
  "Hook events godel listens to.")

(defcustom godel-agent-start-timeout 60
  "Seconds to wait for a session to start (incl. answering the trust dialog)."
  :group 'godel
  :type 'integer)

;;;; Buffers

(defun godel-agent-buffer-name (directory &optional instance)
  "Name for claude-code-ide's buffer in DIRECTORY (and INSTANCE).
Task worktrees get REPO/SLUG so same-named worktrees in different repos
don't collide; other directories keep claude-code-ide's usual name."
  (let ((task (godel-task-by-directory directory)))
    (format "*claude-code[%s%s]*"
            (if task
                (format "%s/%s" (file-name-nondirectory
                                 (directory-file-name (plist-get task :repo)))
                        (plist-get task :slug))
              (file-name-nondirectory (directory-file-name directory)))
            (if instance (concat ":" instance) ""))))

(defun godel-agent-buffer (task)
  "Return TASK's live session buffer, or nil."
  (let ((buf (get-buffer (if (godel-task-pi-p task)
                             (godel-pi-buffer-name task)
                           (godel-agent-buffer-name (plist-get task :worktree))))))
    (and (buffer-live-p buf) buf)))

(defun godel-agent-live-p (task)
  "Non-nil if TASK has a running session."
  (when-let* ((buf (godel-agent-buffer task)))
    (process-live-p (get-buffer-process buf))))

(defun godel-agent-session-window-p (window)
  "Non-nil if WINDOW shows an agent session's buffer."
  (let ((buffer (window-buffer window)))
    (or (string-prefix-p "*claude-code[" (buffer-name buffer))
        (godel-pi-buffer-p buffer))))

(defun godel-agent-content-window (&optional strict)
  "A live window in the main area for showing magit, diffs and files.
Side windows are skipped, and so are windows showing a Claude session, so the
conversation isn't replaced.  The selected window comes first.  If only
Claude windows are left, return one of them, or nil if STRICT.  (The main
window itself can't be used: it's internal once Claude and magit sit side by
side.)"
  (let ((windows (seq-remove (lambda (w) (window-parameter w 'window-side))
                             (window-list nil 'no-minibuf))))
    (or (seq-find (lambda (w) (not (godel-agent-session-window-p w))) windows)
        (and (not strict) (car windows)))))

(defvar godel-agent-fit-session-function nil
  "Function that gives Claude's window its width once it has a neighbour.
Called with Claude's window after `godel-agent-split-content-window' has split
it.  nil leaves the two halves equal.")

(defun godel-agent-split-content-window ()
  "Open a window to the right of Claude's and return it, without selecting it.
For when Claude has the main area to itself.  Show a buffer in it, then call
`godel-agent-content-window-opened'."
  (let* ((claude (godel-agent-content-window))
         (window (split-window claude nil 'right)))
    (when godel-agent-fit-session-function
      (funcall godel-agent-fit-session-function claude))
    window))

(defun godel-agent-content-window-opened (window origin)
  "Record that WINDOW was opened for the buffer it shows now.
`quit-window' there then deletes WINDOW and selects ORIGIN, as for a window
`display-buffer' creates.  Without this it would show Claude, which the split
left in WINDOW's history, a second time."
  (set-window-prev-buffers window nil)
  (set-window-parameter window 'quit-restore
                        (list 'window 'window origin (window-buffer window))))

;;;; Launch

(defun godel-agent--server-socket ()
  "Path of this Emacs's server socket, starting the server if needed."
  (require 'server)
  (unless (server-running-p server-name)
    (server-start))
  (expand-file-name server-name server-socket-dir))

(defun godel-agent-hooks-json ()
  "The --settings JSON that routes godel's hook events to Emacs."
  (json-encode
   `((hooks . ,(mapcar (lambda (event)
                         (cons (intern event)
                               (vector `((hooks . [((type . "command")
                                                    (command . ,(format "%s %s"
                                                                        (shell-quote-argument godel-hook-program)
                                                                        event)))])))))
                       godel-agent-hook-events)))))

(defun godel-agent-flags (task launch &optional resume)
  "CLI flags (one string) for TASK with LAUNCH from `godel-models-launch-env'.
With RESUME, resume the task's session instead of starting it.

A resumed session is always given --model.  LAUNCH's args name the model
for anything but Not Diamond.  For Not Diamond they don't: the wrapper adds
`--model notdiamond...' to a fresh launch, but not to one that resumes, where
it leaves the model to the session.  Then nothing says which model the
session is on, so `godel-agent-check-launch' can't tell (it reported
\"couldn't find Claude's --model\"), and a task switched from another model
to Not Diamond would come back on the old one."
  (mapconcat #'shell-quote-argument
             (append (if resume
                         (list "--resume" (plist-get task :session-id))
                       (list "--session-id" (plist-get task :session-id)))
                     (list "--settings" (godel-agent-hooks-json))
                     (when-let* (((and resume (not (member "--model" (plist-get launch :args)))))
                                 (model (plist-get task :model)))
                       (list "--model" model))
                     (plist-get launch :args)
                     (when-let* ((mode (plist-get task :permission-mode)))
                       (list "--permission-mode" mode)))
             " "))

(defvar godel-agent--starting (make-hash-table :test #'equal)
  "Task ID -> ON-LAUNCH callbacks, while that task's session is starting.")

(defun godel-agent-starting-p (task)
  "Non-nil while TASK's session is being started."
  (gethash (plist-get task :id) godel-agent--starting))

(defun godel-agent--launched (id buffer)
  "Finish starting task ID: call every waiting ON-LAUNCH with BUFFER."
  (let ((callbacks (gethash id godel-agent--starting)))
    (remhash id godel-agent--starting)
    (dolist (cb (reverse callbacks))
      (ignore-errors (funcall cb buffer)))))

(defun godel-agent-start (task &optional resume on-launch)
  "Start (or with RESUME, resume) TASK's Claude session.
The prompt in the task's :pending-prompt is sent once the session has
started on the right model.  ON-LAUNCH, if non-nil, is called with the
session buffer once the launch has returned (nil if it failed); that's
the safe moment to show the buffer.

Only one start runs per task: if one is already in progress, ON-LAUNCH
just waits for it.  Another start can be triggered while one is pending
\(e.g. a workspace switch and RET both resuming), and two launches in one
directory would make claude-code-ide ask for an instance name."
  (let* ((id (plist-get task :id))
         (task (or (godel-task-get id) task))
         (on-launch (or on-launch #'ignore)))
    (if (godel-agent-starting-p task)
        (push on-launch (gethash id godel-agent--starting))
      (godel-agent--start task resume on-launch))))

(defun godel-agent--start (task resume on-launch)
  (let ((id (plist-get task :id)))
    (puthash id (list on-launch) godel-agent--starting)
    ;; A resumed session comes back in the state it was in (e.g. still
    ;; ready for review); see the SessionStart case in godel-status.el.
    (when resume
      (godel-task-update id :resume-state (if (memq (plist-get task :state) '(needs-review idle))
                                               (plist-get task :state)
                                             'idle)))
    (godel-task-update id :state 'setting-up
                       :last-event (cond (resume "resuming the session")
                                         ((godel-task-pi-p task) "getting Pi ready")
                                         (t "checking the notdiamond proxy")))
    (godel-agent-prepare
     (plist-get task :model)
     (lambda (ok &optional err)
       (if (not ok)
           (progn (godel-task-update id :state 'stopped :last-event (or err "proxy check failed"))
                  (godel-agent--launched id nil))
         (condition-case e
             (let ((task (godel-task-get id)))
               ;; Last guard: never a second session in the same worktree.
               (unless (godel-agent-live-p task)
                 (godel-agent--launch task resume))
               (godel-agent--launched id (godel-agent-buffer (godel-task-get id))))
           (error (godel-task-update id :state 'stopped
                                     :last-event (format "launch failed: %s"
                                                         (error-message-string e)))
                  (godel-agent--launched id nil))))))))

(defun godel-agent--launch (task resume)
  "Start TASK's session, or with RESUME bring it back."
  (if (godel-task-pi-p task)
      (godel-pi-start task (godel-agent--server-socket))
    (godel-agent--launch-claude task resume)))

(defun godel-agent--launch-claude (task resume)
  (require 'claude-code-ide)
  (let* ((id (plist-get task :id))
         (entry (or (godel-models-find (plist-get task :model))
                    (error "Unknown model %s" (plist-get task :model))))
         (launch (godel-models-launch-env entry (or (plist-get task :effort)
                                                    godel-default-effort)))
         (socket (godel-agent--server-socket))
         (default-directory (plist-get task :worktree))
         (process-environment (cons (concat "GODEL_SERVER=" socket)
                                    (plist-get launch :env)))
         (claude-code-ide-cli-path godel-claude-program)
         (claude-code-ide-cli-extra-flags (godel-agent-flags task launch resume))
         (claude-code-ide-focus-on-open nil))
    (godel-task-update id :expect-model (plist-get launch :expect)
                       :model-actual nil
                       :last-event (format "starting Claude on %s" (plist-get entry :name)))
    (save-window-excursion (claude-code-ide))
    (godel-agent--watch-trust id)))

(defun godel-agent-prepare (value callback)
  "Get everything ready to run model VALUE, then call CALLBACK with t.
CALLBACK gets nil and the reason if that isn't possible.  For Claude that is
the notdiamond proxy; for Pi see `godel-pi-prepare'."
  (if (eq (godel-models-harness value) 'pi)
      (godel-pi-prepare value callback)
    (godel-models-ensure-proxy callback)))

(defun godel-agent--started-p (id)
  "Non-nil once task ID's session has reported SessionStart."
  (plist-get (godel-task-get id) :model-actual))

(defun godel-agent--watch-trust (id)
  "Until task ID's session starts, answer the trust dialog if it appears."
  (let* ((task (godel-task-get id))
         (buffer (godel-agent-buffer task)))
    (godel-tui-wait
     buffer
     (lambda (text) (or (godel-agent--started-p id) (godel-tui-trust-dialog-p text)))
     godel-agent-start-timeout
     (lambda (text)
       (cond
        ((godel-agent--started-p id))
        ((null text)
         (when (godel-task-get id)
           (godel-task-update id :state 'stopped :last-event "session didn't start")))
        ;; A new chat's folder: godel has just made it and it's empty, so
        ;; there is nothing in it to distrust (and every chat has a new one).
        ((or (and (godel-task-chat-p task) (directory-empty-p (plist-get task :worktree)))
             (y-or-n-p (format "godel: Claude asks whether to trust %s.  Trust it? "
                               (abbreviate-file-name
                                (plist-get task (if (godel-task-chat-p task) :worktree :repo))))))
         (godel-agent--answer-trust id buffer))
        (t
         (with-current-buffer buffer (ghostel-send-key "escape"))
         (godel-task-update id :state 'stopped :last-event "repo not trusted")))))))

(defun godel-agent--answer-trust (id buffer &optional retries)
  "Move the trust dialog's cursor to \"Yes\" in BUFFER, check it, confirm.
The dialog drops keys pressed just after it appears, so a press that didn't
move the cursor within a second is repeated, up to RETRIES (default 5) times."
  (with-current-buffer buffer (ghostel-send-key "down"))
  (godel-tui-wait
   buffer #'godel-tui-trust-cursor-on-yes-p 1
   (lambda (text)
     (let ((retries (or retries 5)))
       (cond
        (text (with-current-buffer buffer (ghostel-send-key "return")))
        ((and (> retries 0) (buffer-live-p buffer))
         (godel-agent--answer-trust id buffer (1- retries)))
        ((godel-task-get id)
         (godel-task-update id :state 'stopped
                            :last-event "couldn't answer the trust dialog; answer it in the session")))))))

(defun godel-agent-check-launch (procs entry)
  "Check a session's processes against model ENTRY.
PROCS is a list of (ARGS . ENV) for the session process and its
descendants: ARGS and ENV are lists of strings, as in /proc/PID/cmdline
and /proc/PID/environ.  Returns (OK . DETAIL).
- No process may carry a pin variable: with one set, the wrapper drops
  godel's --model and runs the pinned model instead.
- Claude must have been given --model with the entry's value (for Not
  Diamond, any --model notdiamond...)."
  (let* ((pins (delete-dups
                (cl-loop for (_ . env) in procs
                         append (cl-loop for e in env
                                         when (cl-some (lambda (v) (string-prefix-p (concat v "=") e))
                                                       godel-pin-variables)
                                         collect e))))
         (model (cl-loop for (args . _) in procs
                         for tail = (member "--model" args)
                         when (cadr tail) return (cadr tail))))
    (cond
     ((null model) (cons nil "couldn't find Claude's --model"))
     (pins (cons nil (format "pin variable in the session: %s" (string-join pins ", "))))
     ((godel-models-router-p entry)
      (if (string-prefix-p "notdiamond" model)
          (cons t model)
        (cons nil (format "Claude was started with --model %s" model))))
     ((equal model (plist-get entry :value)) (cons t model))
     (t (cons nil (format "Claude was started with --model %s, expected %s"
                          model (plist-get entry :value)))))))

(defun godel-agent--proc-file (pid name)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (when (ignore-errors (insert-file-contents-literally (format "/proc/%d/%s" pid name)) t)
      (split-string (decode-coding-string (buffer-string) 'utf-8) "\0" t))))

(defun godel-agent--session-procs (task)
  "(ARGS . ENV) for TASK's session process and all its descendants."
  (when-let* ((buffer (godel-agent-buffer task))
              (proc (get-buffer-process buffer))
              ;; ghostel's native terminal gives Emacs a pipe without a PID;
              ;; it records the child's PID itself.
              (root (or (process-id proc)
                        (process-get proc 'ghostel--native-pid)
                        (buffer-local-value 'ghostel--pid buffer))))
    (let* ((all (mapcar (lambda (pid) (cons pid (alist-get 'ppid (process-attributes pid))))
                        (list-system-processes)))
           (tree (list root)) (queue (list root)))
      (while queue
        (let ((parent (pop queue)))
          (dolist (p all)
            (when (and (eql (cdr p) parent) (not (memq (car p) tree)))
              (push (car p) tree) (push (car p) queue)))))
      (mapcar (lambda (pid) (cons (godel-agent--proc-file pid "cmdline")
                                  (godel-agent--proc-file pid "environ")))
              tree))))

(defun godel-agent--on-session-start (task ok)
  "SessionStart handler: stop on a model mismatch, else send the prompt.
Resumed Claude sessions don't report a model, so their processes are checked.
A Pi session also says where the model's requests go, which must be the proxy
for Claude models."
  (let ((id (plist-get task :id)))
    (when-let* (((and ok (godel-task-pi-p task)))
                (problem (godel-pi-address-problem (plist-get task :model) (plist-get task :base-url))))
      (setq task (godel-task-update id :state 'model-mismatch :last-event problem)
            ok nil))
    (when (and ok (plist-get task :model-check-pending))
      (pcase-let ((`(,good . ,detail)
                   (godel-agent-check-launch (godel-agent--session-procs task)
                                             (godel-models-find (plist-get task :model)))))
        (setq task (godel-task-update id :model-check-pending nil
                                      :model-actual (if good detail (plist-get task :model-actual))
                                      :state (if good (plist-get task :state) 'model-mismatch)
                                      :last-event (if good (format "session resumed on %s" detail)
                                                    detail))
              ok good)))
    (cond
     ((not ok)
      (message "godel: %s %s; stopping it" id (plist-get task :last-event))
      (godel-agent-stop task))
     ((plist-get task :pending-prompt)
      (godel-agent-when-ready
       task 15
       (lambda (ready)
         (if (not ready)
             (godel-task-update id :state 'needs-attention
                                :last-event "couldn't send the prompt; it's saved on the task")
           (godel-agent-send (godel-task-get id) (plist-get task :pending-prompt))
           (godel-task-update id :pending-prompt nil))))))))

(add-hook 'godel-status-session-start-functions #'godel-agent--on-session-start)

;;;; Resuming

(defun godel-agent-resumable-p (task)
  "Non-nil if TASK's session isn't running but can be resumed.
It must have a saved conversation (`godel-task-has-conversation-p'), its
worktree must exist, and it mustn't be starting already or flagged as a
model mismatch \(which needs a deliberate restart).  Uses the task's
current data, not the (possibly stale) plist passed in."
  (setq task (or (godel-task-get (plist-get task :id)) task))
  (and (not (godel-agent-starting-p task))
       (godel-task-has-conversation-p task)
       (plist-get task :session-id)
       (not (memq (plist-get task :state) '(setting-up model-mismatch)))
       (file-directory-p (plist-get task :worktree))
       (not (godel-agent-live-p task))))

(defun godel-agent-ensure-session (task callback)
  "Make sure TASK has a running session, then call CALLBACK with its buffer.
A running session is passed straight away.  A session that can be
resumed (`godel-agent-resumable-p') is resumed, and CALLBACK runs once
the launch has returned.  Otherwise, or if resuming fails, CALLBACK gets
nil."
  (setq task (or (godel-task-get (plist-get task :id)) task))
  (cond
   ((godel-agent-live-p task) (funcall callback (godel-agent-buffer task)))
   ;; Already starting (e.g. from a workspace switch): wait for that start.
   ((godel-agent-starting-p task) (godel-agent-start task t callback))
   ((not (godel-agent-resumable-p task)) (funcall callback nil))
   (t (condition-case err
          (godel-agent-start task t callback)
        (user-error (message "%s" (error-message-string err))
                    (funcall callback nil))))))

;;;; Talking to a session

(defun godel-agent-when-ready (task timeout callback)
  "Call CALLBACK with non-nil once TASK's running session takes a prompt.
It gets nil after TIMEOUT seconds, or if the session ends first."
  (let ((buffer (godel-agent-buffer task)))
    (if (godel-task-pi-p task)
        (godel-pi-wait-ready buffer timeout callback)
      (godel-tui-wait buffer #'godel-tui-input-ready-p timeout callback))))

(defun godel-agent-send (task text)
  "Send TEXT to TASK's session as a prompt."
  (let ((buffer (or (godel-agent-buffer task)
                    (user-error "godel: %s has no running session" (plist-get task :id)))))
    (if (godel-task-pi-p task)
        (godel-pi-send buffer text)
      (with-current-buffer buffer (ghostel-paste-string text))
      ;; Give the TUI a moment to take the paste before submitting it.
      (run-with-timer 0.2 nil (lambda ()
                                (when (buffer-live-p buffer)
                                  (with-current-buffer buffer (ghostel-send-key "return"))))))))

(defun godel-agent-prepare-author (task callback)
  "Get ready to ask TASK's author something, then call CALLBACK.
For when something else is being prepared anyway: a Claude author needs only
the proxy, which that has started, and if a Pi author can't be asked, asking
it says why."
  (if (godel-task-pi-p task)
      (godel-agent-prepare (plist-get task :model) (lambda (&rest _) (funcall callback)))
    (funcall callback)))

(defun godel-agent-author-launch (task)
  "The launch settings of TASK's own model and effort.
Signals an error if the task's are malformed."
  (godel-models-launch-env (or (godel-models-find (plist-get task :model))
                               (godel-models-find "notdiamond[1m]"))
                           (or (plist-get task :effort) godel-default-effort)))

(defun godel-agent-ask-author (task prompt claude-flags callback)
  "Ask TASK's author PROMPT without touching its session; return the process.
A headless, read-only fork of the session answers, or a fresh one on the
task's model if there is no saved conversation.  CALLBACK gets the exit status
and the output, in which the answer is the \"result\" JSON line of a headless
Claude run, whatever the harness.  CLAUDE-FLAGS make Claude read-only.
Needs `godel-agent-prepare' first."
  (if (godel-task-pi-p task)
      (godel-pi-ask-author task prompt callback)
    (let ((launch (godel-agent-author-launch task)) ; so the fork is its own self
           (default-directory (plist-get task :worktree)))
      (godel-models--run
       godel-claude-program
       (append '("-p" "--output-format" "json" "--no-session-persistence")
               claude-flags
               (when (and (godel-task-has-conversation-p task) (plist-get task :session-id))
                 (list "--resume" (plist-get task :session-id) "--fork-session"))
               (plist-get launch :args))
       callback prompt
       ;; Without GODEL_SERVER: a fork never reports as the task, even if
       ;; Emacs itself was started with that variable.
       (cons "GODEL_SERVER" (plist-get launch :env))))))

(defun godel-agent-stop (task)
  "Stop TASK's session (kills its terminal buffer)."
  (when-let* ((buffer (godel-agent-buffer task)))
    (let ((kill-buffer-query-functions nil))
      (kill-buffer buffer))))

(provide 'godel-agent)
;;; godel-agent.el ends here
