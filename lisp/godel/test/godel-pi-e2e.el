;;; godel-pi-e2e.el --- godel against a real Pi -*- lexical-binding: t -*-

;;; Commentary:
;; Run with test/run-pi-tests.sh.  Real Pi processes in real ghostel terminals,
;; godel's extension, bin/godel-hook and this Emacs's own server; only the model
;; server is fake (fake-anthropic.mjs).

;;; Code:

(require 'ert)
(require 'godel)
(require 'server)
(require 'claude-code-ide)
(require 'claude-code-ide-mcp-server)
(require 'claude-code-ide-mcp-http-server)

(defconst godel-pi-e2e--dir (file-name-directory (or load-file-name buffer-file-name)))
(defvar godel-pi-e2e--log nil "The fake server's log of requests.")

(defun godel-pi-e2e-wait (pred &optional secs)
  "Process events until PRED is non-nil or SECS (default 30) pass."
  (let ((deadline (+ (float-time) (or secs 30))))
    (while (and (not (funcall pred)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (funcall pred)))

(defun godel-pi-e2e-requests ()
  "The requests the fake server got, as alists."
  (with-temp-buffer
    (when (file-exists-p godel-pi-e2e--log) (insert-file-contents godel-pi-e2e--log))
    (mapcar (lambda (line) (json-parse-string line :object-type 'alist :array-type 'list :null-object nil))
            (split-string (buffer-string) "\n" t))))

(defun godel-pi-e2e-state (id)
  (plist-get (godel-task-get id) :state))

(defun godel-pi-e2e-settled-p (id text)
  "Non-nil once task ID has finished a turn whose reply matches TEXT."
  (and (memq (godel-pi-e2e-state id) '(idle needs-review))
       (string-match-p text (or (plist-get (godel-task-get id) :last-message) ""))))

(defmacro godel-pi-e2e-with (&rest body)
  "Run BODY with a repo, a fake server and an isolated Pi.  Binds `repo'."
  (declare (indent 0))
  `(let* ((tmp (make-temp-file "godel-pi" t))
          (godel-directory (file-name-as-directory (expand-file-name "home" tmp)))
          (godel-worktree-root (file-name-as-directory (expand-file-name "worktrees" tmp)))
          (repo (file-name-as-directory (expand-file-name "repo" tmp)))
          (agent (expand-file-name "agent" tmp))
          (godel-task--tasks (make-hash-table :test #'equal))
          (godel-task--loaded-repos nil)
          (godel-event-functions nil)
          (godel-pi-program (getenv "GODEL_PI"))
          (godel-pi--cache nil)
          (godel-pi--ready-providers nil)
          (godel-pi--keys '(("ANTHROPIC_API_KEY" . "fake-key")))
          (godel-pi-e2e--log (expand-file-name "requests" tmp))
          (claude-code-ide-enable-mcp-server t)
          (server-name "godel-pi-e2e")
          (server-socket-dir (expand-file-name "server" tmp))
          (process-environment (append (list (concat "PI_CODING_AGENT_DIR=" agent) "PI_OFFLINE=1"
                                             "GIT_AUTHOR_NAME=t" "GIT_AUTHOR_EMAIL=t@t"
                                             "GIT_COMMITTER_NAME=t" "GIT_COMMITTER_EMAIL=t@t")
                                       process-environment))
          (output (generate-new-buffer " *fake-anthropic*"))
          (fake (make-process :name "fake-anthropic" :buffer output :noquery t
                              :connection-type 'pipe
                              :command (list "node" (expand-file-name "fake-anthropic.mjs" godel-pi-e2e--dir)
                                             godel-pi-e2e--log)))
          (port (progn (godel-pi-e2e-wait (lambda () (with-current-buffer output (> (buffer-size) 1))) 10)
                       (string-to-number (with-current-buffer output (buffer-string)))))
          (godel-proxy-address (cons "127.0.0.1" port)))
     (make-directory (expand-file-name "extensions" agent) t)
     (make-directory repo t)
     (with-temp-file (expand-file-name "extensions/notdiamond-marker.ts" agent)
       (insert "export default (pi) => pi.on('before_provider_headers', (e, ctx) => {"
               " e.headers['x-session-id'] = ctx.sessionManager.getSessionId(); });"))
     (with-temp-file (expand-file-name "models.json" agent)
       (insert (json-encode
                `((providers
                   . ((anthropic
                       . ((baseUrl . ,(format "http://127.0.0.1:%d" port))
                          (models . [((id . "notdiamond") (name . "Not Diamond (routed)")
                                      (api . "anthropic-messages") (reasoning . t) (input . ["text"])
                                      (contextWindow . 1000000) (maxTokens . 64000)
                                      (cost . ((input . 0) (output . 0) (cacheRead . 0) (cacheWrite . 0))))])))))))))
     (let ((default-directory repo))
       (call-process "git" nil nil nil "init" "-q" "-b" "main")
       (call-process "git" nil nil nil "commit" "-q" "--allow-empty" "-m" "init"))
     (server-start)
     (cl-letf (((symbol-function 'godel-notify) #'ignore)
               ((symbol-function 'claude-code-ide--display-buffer-in-side-window) #'ignore))
       (unwind-protect (progn ,@body)
         (dolist (buffer (buffer-list))
           (when (and (buffer-live-p buffer) (godel-pi-buffer-p buffer))
             (let ((kill-buffer-query-functions nil)) (kill-buffer buffer))))
         (delete-process fake)
         (kill-buffer output)
         (server-start t)
         (accept-process-output nil 0.3)
         (delete-directory tmp t)))))

(defun godel-pi-e2e-task (repo prompt &rest props)
  "Create a Pi task in REPO with PROMPT, start it, and return its ID."
  (plist-get (godel-new--create repo (append props (list :base "main" :model "anthropic/notdiamond"
                                                         :effort "medium" :harness 'pi))
                                prompt)
             :id))

(ert-deftest godel-pi-e2e-author ()
  "A Pi task from its prompt to a draft of the commit, with a restart."
  (godel-pi-e2e-with
    (let ((id (godel-pi-e2e-task repo "The title\nEDIT the file\nwith two lines")))
      ;; Start, prompt, tool, done; the change makes it ready for review.
      (should (godel-pi-e2e-wait (lambda () (godel-pi-e2e-settled-p id "All done"))))
      (let ((task (godel-task-get id)))
        (should (eq (plist-get task :state) 'needs-review))
        (should (equal (plist-get task :model-actual) "anthropic/notdiamond"))
        (should (string-match-p "bash(echo" (plist-get task :last-tool)))
        (should (godel-task-has-conversation-p task))
        (should (equal (buffer-name (godel-agent-buffer task)) (format "*pi[repo/%s]*" (plist-get task :slug))))
        ;; Pi's session is godel's, and so is the one the proxy sees.
        (dolist (request (godel-pi-e2e-requests))
          (should (equal (alist-get 'session request) (plist-get task :session-id)))
          (should (equal (alist-get 'key request) "fake-key")))
        ;; A follow-up.
        (godel-agent-send task "And /now this: héllo")
        (should (godel-pi-e2e-wait (lambda () (godel-pi-e2e-settled-p id "héllo"))))
        ;; Stop and bring it back, on another model: the same conversation.
        (godel-agent-stop task)
        (accept-process-output nil 1)
        (godel-task-update id :state 'idle :model "anthropic/claude-haiku-5-5" :effort "low")
        (godel-agent-start (godel-task-get id) t)
        (should (godel-pi-e2e-wait (lambda () (equal (plist-get (godel-task-get id) :model-actual)
                                                     "anthropic/claude-haiku-5-5"))))
        (should (eq (godel-pi-e2e-state id) 'idle))
        (let (sent)
          (godel-review--send-to-author (godel-task-get id) "Third message" (lambda () (setq sent t)))
          (should (godel-pi-e2e-wait (lambda () (and sent (godel-pi-e2e-settled-p id "Third"))))))
        (let ((request (car (last (godel-pi-e2e-requests)))))
          (should (equal (alist-get 'model request) "claude-haiku-5-5"))
          (should (string-match-p "EDIT the file" (json-encode (alist-get 'messages request)))))
        ;; Asking a copy of it leaves the session alone.
        (let ((file (plist-get (godel-task-get id) :transcript))
              before draft)
          (setq before (file-attribute-size (file-attributes file)))
          (godel-ship-draft (godel-task-get id) (lambda (result &optional err) (setq draft (or result err))))
          (should (godel-pi-e2e-wait (lambda () draft)))
          (should (equal draft '("Set x" "Set x" "It sets x.")))
          (should (= before (file-attribute-size (file-attributes file))))
          (let ((request (car (last (godel-pi-e2e-requests)))))
            (should-not (equal (alist-get 'session request) (plist-get task :session-id)))
            (should (string-match-p "Third message" (json-encode (alist-get 'messages request))))))))))

(ert-deftest godel-pi-e2e-author-copy-is-read-only ()
  "The copy of the author that answers questions can't change anything.
Not what it is told, but what Pi does if the model tries: for some models the
request still declares every tool the session had."
  (godel-pi-e2e-with
    (dolist (model '("anthropic/claude-haiku-5-5" "anthropic/notdiamond"))
      (let ((id (godel-pi-e2e-task repo "Hello" :model model))
            output)
        (should (godel-pi-e2e-wait (lambda () (godel-pi-e2e-settled-p id "Reply"))))
        (godel-agent-ask-author (godel-task-get id) "EDIT the file" nil (lambda (_ out) (setq output out)))
        (should (godel-pi-e2e-wait (lambda () output)))
        (should (string-match-p "Tool bash not found"
                                (json-encode (alist-get 'messages (car (last (godel-pi-e2e-requests)))))))
        (should-not (file-exists-p (expand-file-name "app.py" (plist-get (godel-task-get id) :worktree))))))))

(ert-deftest godel-pi-e2e-reviewer ()
  "Pi reviews a task and walks through it, briefed by its Pi author."
  (godel-pi-e2e-with
    (let ((id (godel-pi-e2e-task repo "EDIT the file"))
          activities)
      (should (godel-pi-e2e-wait (lambda () (godel-pi-e2e-settled-p id "All done"))))
      (setq godel-event-functions
            (list (lambda (task _) (cl-pushnew (plist-get task :review-activity) activities :test #'equal))))
      (godel-reviewer-run (godel-task-get id) "anthropic/notdiamond")
      (should (godel-pi-e2e-wait (lambda () (memq (plist-get (godel-task-get id) :review-status) '(done failed)))))
      (let ((task (godel-task-get id)))
        (should (equal (plist-get task :review-note) "1 finding (briefed by the author)"))
        (should (equal (plist-get (car (plist-get task :findings)) :text) "Why 1?"))
        (should (member "read(app.py)" activities))
        ;; The review neither reported as the task nor could change anything.
        (should (eq (plist-get task :state) 'needs-review))
        (should (equal (alist-get 'tools (car (last (godel-pi-e2e-requests)))) '("read" "grep" "find" "ls"))))
      ;; The walkthrough's comment arrives through the tool in this Emacs.
      (cl-letf (((symbol-function 'godel-reviewer--can-open-here-p) (lambda (_) t)))
        (godel-reviewer-walkthrough (godel-task-get id) "anthropic/notdiamond"))
      (should (godel-pi-e2e-wait (lambda () (plist-get (godel-task-get id) :comments))))
      (let ((task (godel-task-get id)))
        (should (equal (plist-get (car (plist-get task :comments)) :text) "[walkthrough] from pi"))
        (should (godel-reviewer--walkthrough-buffer task))
        (should (eq (plist-get task :state) 'needs-review))
        (should (equal (sort (alist-get 'tools (car (last (godel-pi-e2e-requests)))) #'string<)
                       '("find" "grep" "ls" "mcp__emacs_tools__godel_add_comment"
                         "mcp__emacs_tools__godel_list_comments" "mcp__emacs_tools__godel_show_location" "read")))))))

(ert-deftest godel-pi-e2e-problems ()
  "What goes wrong is said on the task."
  (godel-pi-e2e-with
    ;; The provider refuses the key.
    (let ((id (godel-pi-e2e-task repo "REFUSE this")))
      (should (godel-pi-e2e-wait (lambda () (eq (godel-pi-e2e-state id) 'needs-attention))))
      (should (string-match-p "invalid x-api-key" (plist-get (godel-task-get id) :last-event))))
    ;; No key at all.
    (let ((id (godel-pi-e2e-task repo "Hello" :model "openai/gpt-5.5")))
      (should (godel-pi-e2e-wait (lambda () (eq (godel-pi-e2e-state id) 'stopped))))
      (should (string-match-p "no key for openai" (plist-get (godel-task-get id) :last-event))))
    ;; Claude's requests don't go to the proxy: stopped before the prompt.
    (let* ((sent (length (godel-pi-e2e-requests)))
           (godel-pi-prepare-stub (lambda (_value callback) (funcall callback t)))
           (id (cl-letf (((symbol-function 'godel-pi-prepare) godel-pi-prepare-stub)
                         ((symbol-function 'godel-models--proxy-address) (lambda () '("127.0.0.1" . 1))))
                 (let ((id (godel-pi-e2e-task repo "Hello")))
                   (godel-pi-e2e-wait (lambda () (eq (godel-pi-e2e-state id) 'model-mismatch)))
                   id))))
      (should (eq (godel-pi-e2e-state id) 'model-mismatch))
      (should (string-match-p "not to the Not Diamond proxy" (plist-get (godel-task-get id) :last-event)))
      (should (= sent (length (godel-pi-e2e-requests)))))
    ;; Pi can't start: its last words are the reason.
    (let ((godel-pi-extension (expand-file-name "missing.ts" tmp)))
      (let ((id (godel-pi-e2e-task repo "Hello")))
        (should (godel-pi-e2e-wait (lambda () (eq (godel-pi-e2e-state id) 'stopped))))
        (should (string-match-p "Pi didn't start: ." (plist-get (godel-task-get id) :last-event)))))))

(ert-deftest godel-pi-e2e-models ()
  "Pi's model list, asked for the way godel does it."
  (godel-pi-e2e-with
    (let (models)
      (cl-letf (((symbol-function 'godel-pi--load-keys) (lambda (callback) (funcall callback))))
        (let ((keys godel-pi--keys))
          (godel-pi-refresh (lambda (result) (setq models result)))
          (setq godel-pi--keys keys)))
      (should (godel-pi-e2e-wait (lambda () models)))
      (should (godel-models-router-p (car models)))
      (should (godel-pi-find "anthropic/claude-haiku-5-5"))
      (should (cl-every (lambda (m) (equal (godel-pi-provider (plist-get m :value)) "anthropic")) models)))))

(provide 'godel-pi-e2e)
;;; godel-pi-e2e.el ends here
