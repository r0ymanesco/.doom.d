;;; godel-logs.el --- A session's Not Diamond requests -*- lexical-binding: t -*-

;;; Commentary:
;; `godel-logs-toggle' (SPC G l) opens a panel along the bottom of the frame
;; that follows `notdiamond logs -f', showing only the requests of the session
;; of the task (or chat) you're in.  Pi sends its session ID to the proxy too,
;; but its OpenAI and Gemini requests don't go there, so they have no log.
;;
;; The CLI's table doesn't say which session a request belongs to; its --json
;; entries do (`ccSessionId').  So each panel runs `notdiamond logs --json -f',
;; keeps its session's entries and draws the CLI's columns itself (`notdiamond
;; logs --help' explains them).
;;
;;   q  close the panel     gr  read the log again
;;
;; There is one panel buffer per task.  It keeps following while its window
;; isn't showing (in another workspace, or after `SPC w o'); closing the panel
;; stops it.  When the task moves to a new session (e.g. after /clear), the
;; panel starts over with that one.
;;
;; `notdiamond logs' reads only the current log file, and with -f it goes quiet
;; once the proxy rotates that file (at 5 MB); gr picks up the new one.

;;; Code:

(require 'ansi-color)
(require 'let-alist)
(require 'seq)
(require 'subr-x)
(require 'godel-task)
(require 'godel-models)
(require 'godel-pi)
(require 'godel-board)

(declare-function evil-define-key* "evil-core" (state keymap key def &rest bindings))

(defcustom godel-logs-height 12
  "Height of the Not Diamond logs panel, in lines."
  :group 'godel
  :type 'integer)

(defconst godel-logs--lines 100000
  "How many recent entries to ask for: more than a log file holds.
They're counted before the other sessions' are left out, so a small number
could miss this session's altogether.")

(defvar-local godel-logs--task nil "ID of the task whose session is shown.")
(defvar-local godel-logs--session nil "ID of the session whose requests are shown.")
(defvar-local godel-logs--process nil "The `notdiamond logs' process being read.")
(defvar-local godel-logs--partial "" "Output after the last complete line.")
(defvar-local godel-logs--last-line nil "The last complete line of output.")

;;;; Rows

(defconst godel-logs--format "%-8s  %-30s  %-6s  %-11s  %-10s  %-7s  %-4s  %-13s  %14s  %8s"
  "Format of the header and of every row.")

(defconst godel-logs--header
  (format godel-logs--format "time" "model" "effort" "route" "complexity" "lambda"
          "http" "req-id" "latency" "tokens"))

(defun godel-logs--paint (string &optional colour)
  "STRING in the theme's ANSI COLOUR (a symbol), or dimmed without one."
  (godel-board--paint
   string (if-let* ((fg (and colour (face-foreground (intern (format "ansi-color-%s" colour)) nil t))))
              (list :foreground fg)
            'shadow)))

(defun godel-logs--text (value)
  "VALUE as text on one line: a provider's error may span several."
  (replace-regexp-in-string "[[:cntrl:]]+" " " (format "%s" value)))

(defun godel-logs--request-id (route id)
  "The first 8 characters of ID, marked like the CLI does for ROUTE."
  (let ((short (and id (truncate-string-to-width id 8))))
    (cond ((and short (equal route "server")) (godel-logs--paint (concat "req_" short) 'blue))
          ((and short (equal route "reuse")) (godel-logs--paint (concat "↻" short)))
          (t (godel-logs--paint "-")))))

(defun godel-logs--row (entry)
  "ENTRY, a request from the log (an alist), as a row of the table."
  (let-alist entry
    (let ((total (or .totalMs .latencyMs 0)))
      (concat
       (format godel-logs--format
               (godel-logs--paint (format-time-string "%H:%M:%S" (/ (or .timestamp 0) 1000)))
               (truncate-string-to-width (or .model "—") 30 nil nil "…")
               (godel-board--paint (or .effort "-") 'bold)
               (godel-logs--paint (or .routeSource "-")
                                  (pcase .routeSource
                                    ((or "server" "chat") 'green)
                                    ("fallback" 'yellow)))
               (godel-logs--paint (or .complexity "—")
                                  (pcase .complexity ("moderate" 'cyan) ("complex" 'magenta)))
               (cond ((null .lambdaVersion) (godel-logs--paint "—"))
                     ((string-prefix-p "quality-" .lambdaVersion)
                      (godel-logs--paint "quality" 'magenta))
                     (t (godel-logs--paint "default")))
               (godel-logs--paint (format "%s" (or .status "-"))
                                  (if (and .status (< .status 400)) 'green 'red))
               (godel-logs--request-id .routeSource .requestId)
               (if .ttftMs (format "%s→%sms" .ttftMs total) (format "%sms" total))
               (godel-logs--paint (if .outputTokens (format "%stok" .outputTokens) "-")))
       (when (and .servedModel (not (equal .servedModel .model)))
         (godel-logs--paint (concat "  → " .servedModel) 'yellow))
       (when .fallbackReason
         (godel-logs--paint (format "  (%s)" (string-replace "_" " " (godel-logs--text .fallbackReason)))
                            'yellow))
       (when .error (godel-logs--paint (concat "  " (godel-logs--text .error)) 'red))
       (when .warning (godel-logs--paint (concat "  " (godel-logs--text .warning)) 'yellow))))))

(defun godel-logs--entry (line session)
  "The request on LINE of the log if it is one of SESSION's, else nil.
The log also has lines that aren't JSON (the proxy's own messages)."
  ;; Only parse lines that can match: most belong to other sessions.
  (when (string-search session line)
    (ignore-errors
      (let ((entry (json-parse-string line :object-type 'alist
                                      :null-object nil :false-object nil)))
        (and (equal (alist-get 'ccSessionId entry) session) entry)))))

;;;; The buffer

(defvar-keymap godel-logs-mode-map
  :parent special-mode-map
  "q" #'godel-logs-close
  "g r" #'godel-logs-restart)

(define-derived-mode godel-logs-mode special-mode "godel-logs"
  "The Not Diamond requests of a task's session, as they come in."
  (setq truncate-lines t)
  (setq-local revert-buffer-function (lambda (&rest _) (godel-logs-restart)))
  (setq header-line-format
        (concat (propertize " " 'display '(space :align-to 0))
                (propertize godel-logs--header 'face 'bold)))
  (add-hook 'window-buffer-change-functions #'godel-logs--scroll-to-end nil t))

(with-eval-after-load 'evil
  (evil-define-key* '(normal motion) godel-logs-mode-map
    "q" #'godel-logs-close
    "gr" #'godel-logs-restart))

(defun godel-logs--buffer-name (task)
  (format "*godel-logs: %s*" (plist-get task :slug)))

(defun godel-logs--last-row ()
  "Start of the buffer's last line."
  (save-excursion (goto-char (point-max)) (pos-bol)))

(defun godel-logs--scroll-to-end (window)
  "Put WINDOW's cursor on the last row, at the bottom of the window.
Runs whenever a window starts showing the panel: requests may have come in
while it wasn't showing (its workspace wasn't current)."
  (with-selected-window window
    (goto-char (godel-logs--last-row))
    (recenter -1)))

(defun godel-logs--append (rows)
  "Add ROWS (strings) at the end.
Windows whose cursor is on the last row stay on it; others don't move, so you
can read back while requests come in."
  (let* ((inhibit-read-only t)
         (last-row (godel-logs--last-row))
         (following (seq-filter (lambda (window) (>= (window-point window) last-row))
                                (get-buffer-window-list nil nil t))))
    (save-excursion
      (goto-char (point-max))
      (dolist (row rows) (insert "\n" row)))
    (mapc #'godel-logs--scroll-to-end following)))

;;;; Reading the log

(defun godel-logs--filter (process output)
  "Add the session's requests in OUTPUT, read from PROCESS, to its buffer."
  (when (buffer-live-p (process-buffer process))
    (with-current-buffer (process-buffer process)
      (let ((lines (split-string (concat godel-logs--partial output) "\n")))
        (setq godel-logs--partial (car (last lines))
              lines (butlast lines))
        (when lines
          (setq godel-logs--last-line (car (last lines)))
          (when-let* ((entries (delq nil (mapcar (lambda (line)
                                                   (godel-logs--entry line godel-logs--session))
                                                 lines))))
            (godel-logs--append (mapcar #'godel-logs--row entries))))))))

(defun godel-logs--sentinel (process event)
  "Say in the panel that PROCESS ended with EVENT, and why if it told us.
Not when the panel stopped it itself, to start over or to close."
  (when (and (not (process-live-p process)) (buffer-live-p (process-buffer process)))
    (with-current-buffer (process-buffer process)
      (when (eq process godel-logs--process)
        (let ((reason (if (string-empty-p godel-logs--partial) godel-logs--last-line
                        godel-logs--partial)))
          (godel-logs--append
           (list (godel-logs--paint
                  (format "notdiamond logs ended (%s)%s; gr starts it again" (string-trim event)
                          ;; An entry isn't an explanation.
                          (if (and reason (not (string-prefix-p "{" reason)))
                              (concat ": " (godel-logs--text reason))
                            ""))
                  'yellow))))))))

(defun godel-logs--start (buffer task)
  "Fill BUFFER with the requests of TASK's session, and follow new ones."
  (with-current-buffer buffer
    (let ((old godel-logs--process)
          (inhibit-read-only t))
      (setq godel-logs--process nil)
      (when old (delete-process old))
      (setq godel-logs--task (plist-get task :id)
            godel-logs--session (plist-get task :session-id)
            godel-logs--partial ""
            godel-logs--last-line nil)
      (erase-buffer)
      (insert (godel-logs--paint (format "Requests of session %s" godel-logs--session)))
      ;; Not in the worktree, which may be gone.
      (let ((default-directory (expand-file-name "~/")))
        (setq godel-logs--process
              (make-process
               :name "godel-logs" :buffer buffer :noquery t :connection-type 'pipe
               :coding 'utf-8-unix
               :command (list godel-notdiamond-program "logs" "--json" "-f"
                              "-n" (number-to-string godel-logs--lines))
               :filter #'godel-logs--filter
               :sentinel #'godel-logs--sentinel))))))

(defun godel-logs--on-task-change (task change)
  "Keep TASK's panel, if it has one, on its current session.
CHANGE is `deleted' when the task is torn down; the panel goes with it."
  (when-let* ((buffer (get-buffer (godel-logs--buffer-name task))))
    (cond ((eq change 'deleted) (godel-logs--kill buffer))
          ((not (equal (plist-get task :session-id)
                       (buffer-local-value 'godel-logs--session buffer)))
           (godel-logs--start buffer task)))))

(add-hook 'godel-event-functions #'godel-logs--on-task-change)

;;;; Commands

(defun godel-logs--kill (buffer)
  "Kill the panel BUFFER, which closes its window and stops its process."
  (let ((kill-buffer-query-functions nil))
    (kill-buffer buffer)))

(defun godel-logs--show (buffer)
  "Show the panel BUFFER along the bottom of the frame, without selecting it."
  (when-let* ((window (display-buffer-in-side-window
                       buffer
                       `((side . bottom)
                         ;; Its own slot: in slot 0 it would replace a Doom popup.
                         (slot . -1)
                         (window-height . ,godel-logs-height)
                         (preserve-size . (nil . t))))))
    (set-window-dedicated-p window t)
    window))

;;;###autoload
(defun godel-logs-toggle ()
  "Show or close the Not Diamond requests of the session you're in.
That is the session of the current workspace's task or chat.  The panel
lists its requests so far and follows new ones, like `notdiamond logs -f'."
  (interactive)
  (let* ((task (or (godel-board--workspace-task) (user-error "godel: not in a task's workspace")))
         (name (godel-logs--buffer-name task))
         (buffer (get-buffer name)))
    (cond ((and buffer (get-buffer-window buffer)) (godel-logs--kill buffer))
          (buffer (godel-logs--show buffer))
          ((null (plist-get task :session-id))
           (user-error "godel: %s has no session yet" (plist-get task :id)))
          ((and (godel-task-pi-p task) (not (godel-pi-proxied-p (plist-get task :model))))
           (user-error "godel: requests to %s go straight to it, not through Not Diamond, so there is no log"
                       (godel-pi-provider (plist-get task :model))))
          (t
           (setq buffer (get-buffer-create name))
           (with-current-buffer buffer
             (godel-logs-mode)
             (setq default-directory (plist-get task :worktree)))
           (condition-case err
               (godel-logs--start buffer task)
             (error (godel-logs--kill buffer)
                    (user-error "godel: can't run notdiamond logs: %s" (error-message-string err))))
           (godel-logs--show buffer)))))

(defun godel-logs-close ()
  "Close the panel and stop following the log."
  (interactive nil godel-logs-mode)
  (godel-logs--kill (current-buffer)))

(defun godel-logs-restart ()
  "Read the log again from the start of the file, then follow it."
  (interactive nil godel-logs-mode)
  (godel-logs--start (current-buffer)
                     (or (godel-task-get godel-logs--task) (user-error "godel: the task is gone"))))

(provide 'godel-logs)
;;; godel-logs.el ends here
