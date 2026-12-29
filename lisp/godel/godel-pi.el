;;; godel-pi.el --- Pi as a second harness -*- lexical-binding: t -*-

;;; Commentary:
;; Everything specific to running Pi (https://github.com/earendil-works/pi)
;; instead of Claude Code.  The rest of godel calls the `godel-agent-*' and
;; `godel-models-*' functions, which come here for a Pi task or model.
;;
;; - A Pi model's value is PROVIDER/ID, e.g. "openai/gpt-5.5"; that is also how
;;   it is told apart from a Claude one (`godel-pi-value-p').
;; - `godel-pi-prepare' runs before any Pi process: is Pi installed, does it
;;   have a key for the provider, and for Claude models and Not Diamond, are
;;   the integration and the proxy there.
;; - The API keys are read from a login shell, kept in memory, and given to Pi
;;   only (`godel-pi--load-keys').
;; - A session runs in a ghostel terminal with godel's extension, pi/godel.ts.
;;   It reports through bin/godel-hook like Claude's hooks, and takes prompts
;;   on a socket, so nothing here reads or types into Pi's screen.
;; - Headless runs (reviews, asking a task's author) use Pi's JSON output,
;;   which `godel-pi-result' turns into the result line Claude would print.
;;
;; See PI-PLAN.md.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'let-alist)
(require 'seq)
(require 'subr-x)
(require 'godel-task)
(require 'godel-models)

(declare-function ghostel-exec "ghostel" (buffer program &optional args identity))
(declare-function claude-code-ide--display-buffer-in-side-window "claude-code-ide" (buffer))
(declare-function claude-code-ide-mcp-server-ensure-server "claude-code-ide-mcp-server" ())
(declare-function claude-code-ide-mcp-server-session-started "claude-code-ide-mcp-server"
                  (&optional session-id project-dir buffer))
(declare-function claude-code-ide-mcp-server-session-ended "claude-code-ide-mcp-server"
                  (&optional session-id))
(defvar ghostel-buffer-name-function)
(defvar ghostel-kill-buffer-on-exit)
(defvar ghostel-exit-functions)
(defvar evil-ghostel-mode)
(defvar evil-ghostel--escape-mode)
(defvar claude-code-ide-focus-on-open)
(defvar claude-code-ide-ghostel-evil-escape)
(defvar godel-agent-start-timeout)
(defvar godel-hook-program)

(defconst godel-pi--dir (file-name-directory (or load-file-name buffer-file-name)))

(defcustom godel-pi-program "pi"
  "Program used to start Pi."
  :group 'godel
  :type 'string)

(defcustom godel-pi-extension (expand-file-name "pi/godel.ts" godel-pi--dir)
  "godel's extension for Pi, loaded into the sessions godel starts."
  :group 'godel
  :type 'file)

(defcustom godel-pi-providers '("anthropic" "openai" "google")
  "Pi providers whose models are offered.
Pi itself also lists every model of any other provider it finds a key for in
the environment, which can be hundreds."
  :group 'godel
  :type '(repeat string))

(defcustom godel-pi-hidden-models
  '("[-.][0-9]\\{8\\}\\'" "-[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\'" "-[0-9]\\{2\\}-[0-9]\\{4\\}\\'"
    "-latest\\'" "healthcare" "cyber" "daybreak" "robotics" "deep-research" "customtools" "gemma"
    ;; Google has retired it for new users: a request gets a 404.
    "\\`gemini-4-argon\\'")
  "Regexps; Pi models whose ID matches one are not offered.
By default dated duplicates of other models, special-purpose ones, and ones
that are retired."
  :group 'godel
  :type '(repeat regexp))

(defcustom godel-pi-default-model "anthropic/notdiamond"
  "Model value for new Pi tasks.  The default is the Not Diamond router."
  :group 'godel
  :type 'string)

(defcustom godel-pi-key-variables '("ANTHROPIC_API_KEY" "OPENAI_API_KEY" "GEMINI_API_KEY")
  "Variables with API keys that Pi gets from your login shell.
godel gives them to Pi only: never to Claude, and it doesn't set them in
Emacs.  A key stored in Pi itself (`pi auth login') takes priority."
  :group 'godel
  :type '(repeat string))

(defconst godel-pi-read-only-tools "read,grep,find,ls"
  "Pi's tools that can't change anything, for reviewers and \"plan\" tasks.")

(defconst godel-pi--dropped-variables
  (append godel-pin-variables
          '("ANTHROPIC_AUTH_TOKEN" "ANTHROPIC_OAUTH_TOKEN" "ANTHROPIC_BASE_URL"
            "GODEL_SERVER" "GODEL_HOOK" "GODEL_INBOX" "GODEL_MCP_URL"))
  "Variables a Pi process never inherits from Emacs.
Other Anthropic credentials would be used without a word if the key were
missing, and godel's own variables are set for each session.")

;;;; Values

(defun godel-pi-value-p (value)
  "Non-nil if model VALUE is one of Pi's, i.e. PROVIDER/ID."
  (and (stringp value) (string-match-p "\\`[^/]+/." value)))

(defun godel-pi-provider (value)
  "The provider of Pi model VALUE."
  (car (split-string value "/")))

(defun godel-pi-proxied-p (value)
  "Non-nil if requests for Pi model VALUE should go through the Not Diamond proxy."
  (member (godel-pi-provider value) '("anthropic" "notdiamond")))

(defun godel-pi--id (value)
  "Pi model VALUE without its provider."
  (substring value (1+ (string-search "/" value))))

(defun godel-pi-router-p (value)
  "Non-nil if Pi model VALUE is the Not Diamond router."
  (string-prefix-p "notdiamond" (godel-pi--id value)))

;;;; Keys and environment

(defvar godel-pi--keys 'unread
  "Alist of (VARIABLE . VALUE) read from the login shell, or `unread'.
Only ever in memory.  Never print it.")

(defun godel-pi--parse-keys (output)
  "The `godel-pi-key-variables' in OUTPUT, which is `env -0' output."
  (cl-loop for entry in (split-string output "\0" t)
           for eq = (string-search "=" entry)
           ;; A shell's start-up files may print before the first entry.
           for name = (and eq (car (last (split-string (substring entry 0 eq) "\n"))))
           when (and (member name godel-pi-key-variables)
                     (not (string-empty-p (substring entry (1+ eq)))))
           collect (cons name (substring entry (1+ eq)))))

(defun godel-pi--load-keys (callback)
  "Read the API keys from a login shell once, then call CALLBACK.
From a shell, not from Emacs's own environment: that can hold older keys
\(Doom's saved environment, see `doom env'), and setting new ones in it would
hand them to every program Emacs starts, Claude included."
  (if (listp godel-pi--keys)
      (funcall callback)
    (godel-models--run
     (or (getenv "SHELL") "/bin/sh") '("-l" "-c" "env -0")
     (lambda (_exit output)
       (setq godel-pi--keys (godel-pi--parse-keys output))
       (funcall callback))
     nil
     ;; Only what the shell sets itself counts, not what it inherits.
     (append godel-pi-key-variables process-environment))))

(defun godel-pi--env (&rest settings)
  "Environment for a Pi process: the API keys, plus SETTINGS (\"VAR=VALUE\")."
  (let ((dropped (append godel-pi--dropped-variables godel-pi-key-variables)))
    (append settings
            (and (listp godel-pi--keys)
                 (mapcar (lambda (key) (concat (car key) "=" (cdr key))) godel-pi--keys))
            dropped
            (cl-remove-if (lambda (entry)
                            (cl-some (lambda (var) (string-prefix-p (concat var "=") entry)) dropped))
                          process-environment))))

;;;; Setup

(defvar godel-pi--ready-providers nil
  "Providers Pi is known to have a credential for (in this Emacs).")

(defun godel-pi-installed-p ()
  "Non-nil if Pi is on `exec-path'."
  (executable-find godel-pi-program))

(defun godel-pi--agent-dir ()
  "Pi's own configuration directory."
  (file-name-as-directory
   (expand-file-name (or (getenv "PI_CODING_AGENT_DIR") "~/.pi/agent"))))

(defun godel-pi--integration-problem (value)
  "Why Pi model VALUE can't go through the Not Diamond proxy, or nil.
Only looks for the integration's files; whether requests really go to the
proxy is checked when a session starts (`godel-pi-address-problem')."
  (let ((dir (godel-pi--agent-dir)))
    (cond
     ((not (godel-pi-proxied-p value)) nil)
     ((not (file-exists-p (expand-file-name "models.json" dir)))
      (format "Not Diamond isn't set up in Pi: no models.json in %s" (abbreviate-file-name dir)))
     ((and (godel-pi-router-p value)
           (not (file-exists-p (expand-file-name "extensions/notdiamond-marker.ts" dir))))
      (format "Not Diamond isn't set up in Pi: no notdiamond-marker.ts in %s"
              (abbreviate-file-name (expand-file-name "extensions/" dir)))))))

(defun godel-pi--check-provider (provider callback)
  "Call CALLBACK with t if Pi has a credential for PROVIDER, else nil and why."
  (if (member provider godel-pi--ready-providers)
      (funcall callback t)
    (godel-models--run
     godel-pi-program (list "auth" "check" "--provider" provider)
     (lambda (exit _output)
       (if (zerop exit)
           (progn (cl-pushnew provider godel-pi--ready-providers :test #'equal)
                  (funcall callback t))
         (funcall callback nil
                  (format "Pi has no key for %s: export it in your shell profile, or run `pi auth login %s --api-key'"
                          provider provider))))
     nil (godel-pi--env))))

(defun godel-pi-prepare (value callback)
  "Make sure Pi can run model VALUE, then call CALLBACK with t.
If it can't, CALLBACK gets nil and the reason."
  (if-let* ((problem (if (godel-pi-installed-p)
                         (godel-pi--integration-problem value)
                       "Pi isn't installed: npm install -g --ignore-scripts @earendil-works/pi-coding-agent")))
      (funcall callback nil problem)
    (godel-pi--load-keys
     (lambda ()
       (godel-pi--check-provider
        (godel-pi-provider value)
        (lambda (ok &optional err)
          (cond ((not ok) (funcall callback nil err))
                ((godel-pi-proxied-p value) (godel-models-ensure-proxy callback))
                (t (funcall callback t)))))))))

(defun godel-pi-address-problem (value base-url)
  "Why BASE-URL is the wrong address for model VALUE's requests, or nil.
A Claude model that doesn't go to the proxy would lose its routing and its
log without any sign of it."
  (when (and base-url (godel-pi-proxied-p value))
    (let* ((url (url-generic-parse-url base-url))
           (proxy (godel-models--proxy-address))
           (local '("127.0.0.1" "localhost" "::1" "[::1]")))
      (unless (and (eql (url-port url) (cdr proxy))
                   (or (equal (url-host url) (car proxy))
                       (and (member (url-host url) local) (member (car proxy) local))))
        (format "Pi sends this model's requests to %s, not to the Not Diamond proxy" base-url)))))

;;;; Models

(defvar godel-pi--cache nil
  "Plist (:models LIST :version STRING :fetched TIME), or nil.")

(defconst godel-pi--router-entry
  '(:value "anthropic/notdiamond" :name "Not Diamond" :harness pi
    :description "Routes each turn to the best model and effort"
    ;; Until Pi has been asked: it has the top two levels only for models whose
    ;; settings map them.
    :efforts ("low" "medium" "high")
    :resolved "anthropic/notdiamond"))

(defun godel-pi-cache-file ()
  (expand-file-name "pi-models.eld" godel-directory))

(defun godel-pi--tokens (n)
  "N tokens as \"400K\" or \"1M\"."
  (if (>= n 1000000) (format "%dM" (/ n 1000000)) (format "%dK" (/ n 1000))))

(defun godel-pi--entry (model)
  "The godel model entry for MODEL, an alist from Pi's model list."
  (let-alist model
    (let ((value (concat .provider "/" .id))
          ;; A level mapped to null isn't supported, and the top two only are if
          ;; they're mapped at all.
          (efforts (and .reasoning
                        (seq-filter (lambda (level)
                                      (let ((mapped (assq (intern level) .thinkingLevelMap)))
                                        (if mapped (cdr mapped)
                                          (not (member level '("xhigh" "max"))))))
                                    godel-effort-levels))))
      (if (godel-pi-router-p value)
          (append (list :value value :resolved value :efforts efforts) godel-pi--router-entry)
        ;; "Haiku 5.5", as Claude Code has it: the board's column is narrow.
        (list :value value :name (string-remove-prefix "Claude " .name) :harness 'pi
              :description
              (string-join
               ;; The ID too, so that you can type either.
               (delq nil (list value
                               (and .contextWindow (concat (godel-pi--tokens .contextWindow) " context"))
                               (and .cost.input .cost.output
                                    (format "$%s in / $%s out per M tokens" .cost.input .cost.output))))
               " · ")
              :efforts efforts
              :resolved value)))))

(defun godel-pi-parse-models (output)
  "Pi's whole model list from OUTPUT of a `get_available_models' request.
Returns godel's model entries, or nil if there is no answer in OUTPUT."
  (cl-loop for line in (split-string output "\n" t)
           for msg = (and (string-prefix-p "{" line)
                          (ignore-errors
                            (json-parse-string line :object-type 'alist :array-type 'list
                                               :null-object nil :false-object nil)))
           when (equal (alist-get 'command msg) "get_available_models")
           return (mapcar #'godel-pi--entry (alist-get 'models (alist-get 'data msg)))))

(defun godel-pi--offered (entries)
  "ENTRIES to offer: `godel-pi-providers' in order, the router first, then newest."
  (cl-loop for provider in godel-pi-providers
           append (sort (seq-filter
                         (lambda (entry)
                           (let ((value (plist-get entry :value)))
                             (and (equal (godel-pi-provider value) provider)
                                  (not (cl-some (lambda (re) (string-match-p re (godel-pi--id value)))
                                                godel-pi-hidden-models)))))
                         entries)
                        (lambda (a b)
                          (let ((a (plist-get a :value)) (b (plist-get b :value)))
                            (cond ((godel-pi-router-p a) (not (godel-pi-router-p b)))
                                  ((godel-pi-router-p b) nil)
                                  (t (string-version-lessp b a))))))))

(defun godel-pi--cached ()
  "The cached model list, read from its file the first time."
  (unless godel-pi--cache
    (setq godel-pi--cache (godel-task--read-file (godel-pi-cache-file))))
  godel-pi--cache)

(defun godel-pi-models ()
  "The Pi models to offer.  Only Not Diamond until Pi has been asked."
  (or (godel-pi--offered (plist-get (godel-pi--cached) :models))
      (list godel-pi--router-entry)))

(defun godel-pi-find (value)
  "The entry of Pi model VALUE.
Also for one that isn't offered (any more), so its tasks keep working."
  (or (cl-find value (plist-get (godel-pi--cached) :models)
               :key (lambda (m) (plist-get m :value)) :test #'equal)
      (if (godel-pi-router-p value)
          (plist-put (plist-put (copy-sequence godel-pi--router-entry) :value value) :resolved value)
        (list :value value :name (godel-pi--id value) :harness 'pi
              :description value :resolved value))))

(defun godel-pi-refresh (&optional callback)
  "Ask Pi for its model list in the background and cache it.
Also reads the API keys again.  CALLBACK, if non-nil, is called with the
new list (or nil on failure)."
  (interactive)
  (setq godel-pi--keys 'unread
        godel-pi--ready-providers nil)
  (godel-pi--load-keys
   (lambda ()
     (godel-models--run
      godel-pi-program '("--version")
      (lambda (_exit version)
        (godel-models--run
         godel-pi-program '("--mode" "rpc" "--no-session")
         (lambda (_exit output)
           (let ((models (godel-pi-parse-models output)))
             (if (not models)
                 (message "godel: couldn't read Pi's model list")
               (setq godel-pi--cache (list :models models :version (string-trim version)
                                           :fetched (float-time)))
               (godel-task--write-file (godel-pi-cache-file) godel-pi--cache))
             (when callback (funcall callback (and models (godel-pi-models))))))
         "{\"id\":\"godel-1\",\"type\":\"get_available_models\"}\n"
         (godel-pi--env)))
      nil (godel-pi--env)))))

(defun godel-pi-refresh-if-stale ()
  "Refresh Pi's model list in the background if Pi is installed and changed."
  (when (godel-pi-installed-p)
    (godel-models--run
     godel-pi-program '("--version")
     (lambda (_exit version)
       (unless (equal (string-trim version) (plist-get (godel-pi--cached) :version))
         (godel-pi-refresh))))))

;;;; Arguments

(defun godel-pi-launch (entry effort)
  "The launch settings for Pi model ENTRY with EFFORT, as a plist.
Like `godel-models-launch-env''s, but without :env: that needs the keys, so
it is made when the process starts (`godel-pi--env').  Not Diamond gets the
effort too, as in Claude: at \"max\" it weighs quality over cost, and below
that it makes no difference."
  (cl-check-type effort (or null string))
  (let ((value (plist-get entry :value)))
    (list :harness 'pi
          :args (append (list "--model" value)
                        (and effort (list "--thinking" effort)))
          :expect (plist-get entry :resolved))))

(defun godel-pi-author-args (task launch trust)
  "Arguments for TASK's own session with LAUNCH from `godel-pi-launch'.
The same for a new session and a resumed one: Pi opens the session with this
ID, or creates it.  TRUST is `approve', `ignore' or nil, see
`godel-pi--trust'."
  (append (list "--session-id" (plist-get task :session-id)
                "--extension" godel-pi-extension
                ;; Pi's default draws full-screen, which leaves nothing in the
                ;; terminal's scrollback.
                "--tui-mode" "regular")
          (plist-get launch :args)
          (when (equal (plist-get task :permission-mode) "plan")
            (list "--tools" godel-pi-read-only-tools))
          (pcase trust ('approve '("--approve")) ('ignore '("--no-approve")))))

(defun godel-pi-headless-args (launch)
  "Arguments for a headless, read-only run with LAUNCH; the prompt goes on stdin."
  (append '("--mode" "json") (plist-get launch :args)
          (list "--tools" godel-pi-read-only-tools "--no-approve")))

;;;; Project trust

(defconst godel-pi--project-files
  '("settings.json" "mcp.json" "extensions" "skills" "prompts" "themes" "SYSTEM.md" "APPEND_SYSTEM.md")
  "Files in a project's .pi folder that Pi only loads from a trusted project.")

(defun godel-pi-trust-needed-p (dir)
  "Non-nil if DIR has files that Pi asks about before loading them."
  (or (cl-some (lambda (file) (file-exists-p (expand-file-name (concat ".pi/" file) dir)))
               godel-pi--project-files)
      (let ((own (expand-file-name "~/.agents/skills")))
        (locate-dominating-file
         dir (lambda (parent)
               (let ((skills (expand-file-name ".agents/skills" parent)))
                 (and (file-directory-p skills) (not (file-equal-p skills own)))))))))

(defun godel-pi--trust-file ()
  "File listing the repos whose Pi files you've trusted."
  (expand-file-name "pi-trust.eld" godel-directory))

(defun godel-pi--trust (task)
  "Whether Pi may load TASK's project files: `approve', `ignore', or nil.
nil if there are none.  Asks once per repo; a \"no\" holds for the task."
  (when (godel-pi-trust-needed-p (plist-get task :worktree))
    (let* ((repo (plist-get task :repo))
           (trusted (godel-task--read-file (godel-pi--trust-file))))
      (cond
       ((member repo trusted) 'approve)
       ((plist-get task :pi-trust))
       ((y-or-n-p (format "godel: %s has its own Pi settings, extensions or skills, which can run code.  Load them? "
                          (abbreviate-file-name repo)))
        (godel-task--write-file (godel-pi--trust-file) (cons repo trusted))
        'approve)
       (t (godel-task-update (plist-get task :id) :pi-trust 'ignore)
          'ignore)))))

;;;; Sessions

(defvar-local godel-pi-inbox nil
  "In a Pi session's buffer, the socket on which it takes prompts.")

(defun godel-pi-buffer-name (task &optional instance)
  "Name of TASK's Pi session buffer, or of the extra session INSTANCE."
  (format "*pi[%s/%s%s]*"
          (file-name-nondirectory (directory-file-name (plist-get task :repo)))
          (plist-get task :slug)
          (if instance (concat ":" instance) "")))

(defun godel-pi-buffer-p (buffer)
  "Non-nil if BUFFER is a Pi session's."
  (string-prefix-p "*pi[" (buffer-name buffer)))

(defun godel-pi--new-inbox ()
  "A path for a new session's socket; Pi makes the file once it's ready.
Short, since a socket's path may have only about 100 characters, and in a
folder only you can open."
  (let ((dir (expand-file-name "godel/" (or (getenv "XDG_RUNTIME_DIR")
                                            (format "/tmp/godel-%d" (user-uid))))))
    (with-file-modes #o700 (make-directory dir t))
    (expand-file-name (format "%d-%06x.sock" (emacs-pid) (random #x1000000)) dir)))

(defun godel-pi--screen-reason (buffer)
  "The last thing written in terminal BUFFER, as a reason for its end."
  (let ((lines (split-string (or (ignore-errors (godel-tui-screen buffer)) "") "\n" t "[ \t]+")))
    (and lines (truncate-string-to-width (car (last lines)) 200 nil nil "…"))))

(declare-function godel-tui-screen "godel-tui" (buffer))

(defun godel-pi--terminal (name dir args settings on-exit)
  "Run Pi with ARGS in a ghostel terminal named NAME in DIR; return the buffer.
SETTINGS (\"VAR=VALUE\") are added to its environment (`godel-pi--env').
ON-EXIT is called with the buffer when Pi ends by itself, just before the
buffer is killed."
  (require 'ghostel)
  (when-let* ((old (get-buffer name)))
    (when (process-live-p (get-buffer-process old))
      (error "%s is already running" name))
    (kill-buffer old))
  (let ((buffer (get-buffer-create name))
        (inbox (godel-pi--new-inbox))
        (program (or (executable-find godel-pi-program)
                     (error "Pi isn't installed"))))
    (condition-case err
        (with-current-buffer buffer
          (setq default-directory (file-name-as-directory dir))
          (let ((process-environment
                 (apply #'godel-pi--env (concat "GODEL_INBOX=" inbox) settings)))
            (ghostel-exec buffer program args))
          ;; After `ghostel-exec': it turns on the mode, which resets these.
          ;; Sessions are found by name, so Pi's title mustn't change it.
          (setq-local godel-pi-inbox inbox
                      ghostel-buffer-name-function nil
                      ghostel-kill-buffer-on-exit t)
          (add-hook 'ghostel-exit-functions (lambda (buf _event) (funcall on-exit buf)) nil t)
          ;; Escape works as it does in Claude's buffers.
          (when (and (bound-and-true-p evil-ghostel-mode)
                     (bound-and-true-p claude-code-ide-ghostel-evil-escape))
            (setq-local evil-ghostel--escape-mode claude-code-ide-ghostel-evil-escape)))
      (error (kill-buffer buffer) (signal (car err) (cdr err))))
    buffer))

(defun godel-pi-start (task server)
  "Start or resume TASK's Pi session, reporting to the Emacs server SERVER."
  (let* ((id (plist-get task :id))
         (entry (godel-pi-find (plist-get task :model)))
         (launch (godel-pi-launch entry (or (plist-get task :effort) godel-default-effort))))
    ;; For `claude-code-ide--display-buffer-in-side-window', which shows it.
    (require 'claude-code-ide nil t)
    (godel-task-update id :expect-model (plist-get launch :expect)
                       :model-actual nil
                       :last-event (format "starting Pi on %s" (plist-get entry :name)))
    (godel-pi--terminal
     (godel-pi-buffer-name task) (plist-get task :worktree)
     (godel-pi-author-args task launch (godel-pi--trust task))
     (list (concat "GODEL_SERVER=" server) (concat "GODEL_HOOK=" godel-hook-program))
     (lambda (buffer) (godel-pi--on-exit id buffer)))
    (run-with-timer godel-agent-start-timeout nil #'godel-pi--start-timeout id
                    (get-buffer (godel-pi-buffer-name task)))))

(defun godel-pi--on-exit (id buffer)
  "Task ID's Pi, in terminal BUFFER, has ended by itself.
Usually it has said so (`SessionEnd'), but not if it failed to start."
  (when-let* ((task (godel-task-get id)))
    (unless (plist-get task :model-actual)
      (godel-task-update id :state 'stopped
                         :last-event (concat "Pi didn't start: "
                                             (or (godel-pi--screen-reason buffer) "no message"))))))

(defun godel-pi--start-timeout (id buffer)
  "Give up on task ID's session in BUFFER if it still hasn't reported."
  (when-let* (((buffer-live-p buffer))
              (task (godel-task-get id)))
    (unless (plist-get task :model-actual)
      (godel-task-update id :state 'stopped :last-event "session didn't start"))))

(defun godel-pi--ready-p (buffer)
  "Non-nil if the Pi session in BUFFER takes prompts."
  (when-let* ((inbox (buffer-local-value 'godel-pi-inbox buffer)))
    (file-exists-p inbox)))

(defun godel-pi-wait-ready (buffer timeout callback)
  "Wait until the Pi session in BUFFER takes prompts.
CALLBACK gets t then, or nil after TIMEOUT seconds or if BUFFER dies."
  (let ((deadline (+ (float-time) timeout)))
    (cl-labels ((poll ()
                  (cond ((not (buffer-live-p buffer)) (funcall callback nil))
                        ((godel-pi--ready-p buffer) (funcall callback t))
                        ((> (float-time) deadline) (funcall callback nil))
                        (t (run-with-timer 0.2 nil #'poll)))))
      (poll))))

(defun godel-pi-send (buffer text)
  "Give TEXT to the Pi session in BUFFER, as a message from you.
It starts a turn, or waits for the running one to end.  A draft in Pi's input
box isn't touched."
  (let ((process (condition-case nil
                     (make-network-process :name "godel-pi-send" :family 'local
                                           :service (buffer-local-value 'godel-pi-inbox buffer)
                                           :coding 'utf-8-unix :noquery t
                                           :filter #'ignore :sentinel #'ignore)
                   (file-error (user-error "godel: the Pi session isn't ready for messages")))))
    (process-send-string process text)
    ;; Ends the message; the answer comes on the other half.
    (process-send-eof process)))

(defun godel-pi-interrupt (buffer)
  "Press Escape in the Pi session in BUFFER, which stops its turn."
  (with-current-buffer buffer
    (ghostel-send-key "escape")))

(declare-function ghostel-send-key "ghostel" (key-name &optional mods))

;;;; Headless runs

(defun godel-pi-result (output)
  "The outcome of a headless run, from its JSON-mode OUTPUT.
As the JSON line Claude's headless runs end with, so the same functions read
both: type \"result\", the final text as \"result\", and \"is_error\".  The
reason for a failure is only in the last message: Pi's exit status is 0 even
if the provider refused the key.  Returns \"\" if there is no answer."
  (let ((message (cl-loop for line in (nreverse (split-string output "\n" t))
                          when (string-prefix-p "{\"type\":\"message_end\"" line)
                          do (let ((msg (alist-get 'message
                                                   (ignore-errors
                                                     (json-parse-string line :object-type 'alist :array-type 'list
                                                                        :null-object nil :false-object nil)))))
                               (when (equal (alist-get 'role msg) "assistant")
                                 (cl-return msg))))))
    (if (null message) ""
      (let ((failed (member (alist-get 'stopReason message) '("error" "aborted"))))
        (json-encode
         `((type . "result")
           (is_error . ,(if failed t :json-false))
           (result . ,(if failed
                          (or (alist-get 'errorMessage message) "the run was stopped")
                        (mapconcat (lambda (part) (or (alist-get 'text part) ""))
                                   (seq-filter (lambda (part) (equal (alist-get 'type part) "text"))
                                               (alist-get 'content message))
                                   "\n")))))))))

(defun godel-pi-ask-author (task prompt callback)
  "Ask TASK's author PROMPT in a copy of its session; return the process.
CALLBACK gets the exit status and the output as `godel-pi-result' gives it.
The copy is read-only, and is written to a temporary folder that is deleted
afterwards (Pi can't fork a session without saving it).  Without a saved
conversation, a new session on the task's model is asked instead."
  (let* ((launch (godel-pi-launch (godel-pi-find (plist-get task :model))
                                  (or (plist-get task :effort) godel-default-effort)))
         (conversation (and (godel-task-has-conversation-p task) (plist-get task :transcript)))
         (dir (and conversation (make-temp-file "godel-pi" t)))
         (default-directory (plist-get task :worktree)))
    (godel-models--run
     godel-pi-program
     (append (if conversation (list "--fork" conversation "--session-dir" dir) '("--no-session"))
             (godel-pi-headless-args launch))
     (lambda (exit output)
       (when dir (ignore-errors (delete-directory dir t)))
       (funcall callback exit (godel-pi-result output)))
     prompt (godel-pi--env))))

(defun godel-pi-activity (msg)
  "A short description of the tool call in JSON-mode event MSG, or nil."
  (when (equal (alist-get 'type msg) "tool_execution_start")
    (let ((input (alist-get 'args msg)))
      (godel-status-tool-summary (alist-get 'toolName msg) input))))

(declare-function godel-status-tool-summary "godel-status" (tool input))

;;;; Walkthroughs

(defun godel-pi-start-walkthrough (task instance launch callback focus)
  "Open a read-only Pi session named INSTANCE in TASK's worktree.
LAUNCH is from `godel-pi-launch'.  The session gets godel's review tools from
the server claude-code-ide runs in Emacs.  CALLBACK gets the buffer once the
session takes prompts, or `:not-ready' or nil as for
`godel-reviewer--start-session'.  FOCUS selects its window."
  (let* ((worktree (plist-get task :worktree))
         (session (format "godel-pi-%s-%s" (plist-get task :id) (format-time-string "%H%M%S%3N")))
         (port (claude-code-ide-mcp-server-ensure-server))
         (buffer (godel-pi--terminal
                  (godel-pi-buffer-name task instance) worktree
                  (append (list "--no-session" "--extension" godel-pi-extension "--tui-mode" "regular"
                                "--no-approve")
                          (plist-get launch :args)
                          (list "--tools" (concat godel-pi-read-only-tools ",mcp__emacs_tools__godel_*")))
                  (and port (list (format "GODEL_MCP_URL=http://localhost:%d/mcp/%s" port session)))
                  (lambda (buffer)
                    (unless (godel-pi--ready-p buffer)
                      (message "godel: Pi didn't start: %s"
                               (or (godel-pi--screen-reason buffer) "no message")))))))
    ;; The tools find the task through this registration.
    (claude-code-ide-mcp-server-session-started session worktree buffer)
    (with-current-buffer buffer
      (add-hook 'kill-buffer-hook
                (lambda () (claude-code-ide-mcp-server-session-ended session)) nil t))
    (let ((claude-code-ide-focus-on-open focus))
      (claude-code-ide--display-buffer-in-side-window buffer))
    (godel-pi-wait-ready buffer 30
                         (lambda (ready)
                           (funcall callback (cond (ready buffer)
                                                   ((buffer-live-p buffer) :not-ready)))))))

(provide 'godel-pi)
;;; godel-pi.el ends here
