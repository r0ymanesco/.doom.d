;;; godel-pi-test.el --- Tests for godel's Pi harness -*- lexical-binding: t -*-

;;; Commentary:
;; Run with test/run-tests.sh.  These don't need Pi; run-pi-tests.sh runs godel
;; against a real one.

;;; Code:

(require 'ert)
(require 'godel-test)

(defmacro godel-pi-test-with-env (&rest body)
  "Run BODY as `godel-test-with-env' does, with Pi's state isolated too."
  (declare (indent 0))
  `(godel-test-with-env
     (let ((godel-pi--cache (list :models (godel-pi-parse-models godel-pi-test-models)))
           (godel-pi--keys '(("ANTHROPIC_API_KEY" . "ant") ("GEMINI_API_KEY" . "gem")))
           (godel-pi--ready-providers nil)
           (process-environment (cons (concat "PI_CODING_AGENT_DIR=" (expand-file-name "pi" tmp))
                                      process-environment)))
       ,@body)))

(defconst godel-pi-test-models
  (concat
   "{\"type\":\"session\"}\n"
   (json-encode
    '((id . "godel-1") (type . "response") (command . "get_available_models") (success . t)
      (data
       . ((models
           . [((id . "claude-haiku-5-5") (name . "Claude Haiku 5.5") (provider . "anthropic") (reasoning . t)
               (cost . ((input . 0.1) (output . 0.5))) (contextWindow . 1000000)
               (thinkingLevelMap . ((minimal . nil) (low . "low") (max . "max"))))
              ((id . "claude-haiku-4-5-20251001") (name . "Dated") (provider . "anthropic") (reasoning . t))
              ((id . "notdiamond") (name . "Not Diamond (routed)") (provider . "anthropic") (reasoning . t)
               (contextWindow . 1000000) (cost . ((input . 0) (output . 0)))
               (thinkingLevelMap . ((xhigh . "xhigh") (max . "max"))))
              ((id . "gemini-3.5-flash") (name . "Gemini 3.5 Flash") (provider . "google") (reasoning . t)
               (contextWindow . 1048576) (thinkingLevelMap . ((xhigh . nil) (max . nil))))
              ((id . "gemini-4-argon") (name . "Retired") (provider . "google"))
              ((id . "gpt-5.4") (name . "GPT-5.4") (provider . "openai") (reasoning . t))
              ((id . "gpt-6.1-sol") (name . "GPT-6.1 Sol") (provider . "openai") (contextWindow . 400000))
              ((id . "gpt-6-cyber") (name . "Special") (provider . "openai"))
              ((id . "nova-lite") (name . "Nova") (provider . "amazon-bedrock"))])))))
   "\n")
  "Output of Pi's model list request.")

(defun godel-pi-test-task (tmp &rest props)
  "A Pi task in a repo under TMP, with PROPS."
  (let ((task (apply #'godel-task-create
                     (append props (list :title "T" :repo (godel-test-repo (expand-file-name "repo" tmp))
                                         :base "main" :session-id "sid" :harness 'pi
                                         :model "anthropic/notdiamond" :effort "low")))))
    (make-directory (plist-get task :worktree) t)
    task))

;;;; Models

(ert-deftest godel-pi-test-values ()
  (should (eq (godel-models-harness "openai/gpt-5.4") 'pi))
  (dolist (value '("sonnet" "claude-fable-5-1[1m]" "notdiamond[1m]" nil))
    (should (eq (godel-models-harness value) 'claude)))
  (should (godel-pi-proxied-p "anthropic/claude-haiku-5-5"))
  (should-not (godel-pi-proxied-p "openai/gpt-5.4")))

(ert-deftest godel-pi-test-models-offered ()
  "The chosen providers' models, in their order: the router, then newest first.
Dated, special and retired ones are hidden."
  (godel-pi-test-with-env
    (should (equal (mapcar (lambda (m) (plist-get m :value)) (godel-pi-models))
                   '("anthropic/notdiamond" "anthropic/claude-haiku-5-5"
                     "openai/gpt-6.1-sol" "openai/gpt-5.4" "google/gemini-3.5-flash")))
    (should (equal (godel-models-efforts (godel-models-find "google/gemini-3.5-flash"))
                   '("low" "medium" "high")))
    (should (equal (godel-models-efforts (godel-models-find "anthropic/claude-haiku-5-5"))
                   '("low" "medium" "high" "max")))
    (should (equal (godel-models-efforts (godel-models-find "anthropic/notdiamond"))
                   godel-effort-levels))
    (should (equal (godel-models-efforts (godel-models-find "openai/gpt-5.4"))
                   '("low" "medium" "high")))
    (should (equal (plist-get (godel-models-find "anthropic/claude-haiku-5-5") :description)
                   "anthropic/claude-haiku-5-5 · 1M context · $0.1 in / $0.5 out per M tokens"))
    (should (godel-models-router-p (godel-models-find "anthropic/notdiamond")))
    ;; A task keeps working on a model that is hidden, or gone.
    (should (equal (plist-get (godel-models-find "anthropic/claude-haiku-4-5-20251001") :name) "Dated"))
    (should (equal (plist-get (godel-models-find "openai/gone") :value) "openai/gone")))
  (should-not (godel-pi-parse-models "Error: something\n")))

(ert-deftest godel-pi-test-launch-args ()
  (godel-pi-test-with-env
    (let ((task (godel-pi-test-task tmp)))
      (cl-flet ((args (value &optional trust &rest props)
                  (godel-pi-author-args (append props task)
                                        (godel-models-launch-env (godel-models-find value) "high") trust)))
        (let ((args (args "openai/gpt-5.4")))
          (should (equal (cadr (member "--session-id" args)) "sid"))
          (should (equal (cadr (member "--model" args)) "openai/gpt-5.4"))
          (should (equal (cadr (member "--thinking" args)) "high"))
          (should (equal (cadr (member "--extension" args)) godel-pi-extension))
          (should (file-exists-p godel-pi-extension))
          (dolist (flag '("--tools" "--approve" "--no-approve")) (should-not (member flag args))))
        ;; The router gets it too: "max" makes it weigh quality over cost.
        (should (equal (cadr (member "--thinking" (args "anthropic/notdiamond"))) "high"))
        (should (member "--approve" (args "openai/gpt-5.4" 'approve)))
        (should (member "--no-approve" (args "openai/gpt-5.4" 'ignore)))
        (should (equal (cadr (member "--tools" (args "openai/gpt-5.4" nil :permission-mode "plan")))
                       "read,grep,find,ls"))
        ;; Claude's modes mean nothing to Pi.
        (should-not (member "--tools" (args "openai/gpt-5.4" nil :permission-mode "auto")))))
    (should-error (godel-models-launch-env (godel-models-find "openai/gpt-5.4") 5))))

;;;; Keys

(ert-deftest godel-pi-test-parse-keys ()
  "Only the variables asked for, whatever the shell's start-up files print."
  (should (equal (godel-pi--parse-keys
                  "Welcome!\nPATH=/bin\0OPENAI_API_KEY=a=b\0GEMINI_API_KEY=\0SECRET=x\0ANTHROPIC_API_KEY=c\0")
                 '(("OPENAI_API_KEY" . "a=b") ("ANTHROPIC_API_KEY" . "c"))))
  (should (equal (godel-pi--parse-keys "Hello\nOPENAI_API_KEY=first\0") '(("OPENAI_API_KEY" . "first")))))

(ert-deftest godel-pi-test-keys-come-from-the-shell ()
  "Not from Emacs's own environment, which may hold older ones."
  (godel-pi-test-with-env
    (let* ((shell (expand-file-name "shell" tmp))
           (process-environment (append (list (concat "SHELL=" shell) "OPENAI_API_KEY=stale"
                                              "GEMINI_API_KEY=stale")
                                        process-environment))
           (godel-pi--keys 'unread)
           done)
      (with-temp-file shell (insert "#!/bin/sh\nexport OPENAI_API_KEY=fresh\nexec env -0\n"))
      (set-file-modes shell #o755)
      (godel-pi--load-keys (lambda () (setq done t)))
      (should (godel-test-wait (lambda () done)))
      (should (equal godel-pi--keys '(("OPENAI_API_KEY" . "fresh"))))
      (should (equal (godel-test-env-value (godel-pi--env) "OPENAI_API_KEY") "fresh"))
      ;; Not in the shell any more: not passed on either.
      (should-not (godel-test-env-value (godel-pi--env) "GEMINI_API_KEY")))))

(ert-deftest godel-pi-test-keys-reach-pi-only ()
  "Pi gets the keys; Claude, the proxy and Emacs itself don't."
  (godel-pi-test-with-env
    (let* ((process-environment (append '("ANTHROPIC_API_KEY=old" "ANTHROPIC_AUTH_TOKEN=x"
                                          "NOTDIAMOND_ROUTING=off" "GODEL_SERVER=elsewhere" "KEEP=1")
                                        process-environment))
           (env (godel-pi--env "GODEL_INBOX=/i"))
           (value (lambda (var) (godel-test-env-value env var))))
      (should (equal (funcall value "ANTHROPIC_API_KEY") "ant"))
      (should (equal (funcall value "GEMINI_API_KEY") "gem"))
      (should (equal (funcall value "GODEL_INBOX") "/i"))
      (should (equal (funcall value "KEEP") "1"))
      (dolist (var '("ANTHROPIC_AUTH_TOKEN" "NOTDIAMOND_ROUTING" "GODEL_SERVER"))
        (should-not (funcall value var)))
      (should-not (string-match-p "ant\\|gem" (or (getenv "ANTHROPIC_API_KEY") "")))
      (should-not (godel-test-env-value
                   (plist-get (godel-models-launch-env godel-test-sonnet "low") :env) "ANTHROPIC_API_KEY")))))

;;;; Setup

(ert-deftest godel-pi-test-prepare-names-what-is-missing ()
  (godel-pi-test-with-env
    (let ((dir (expand-file-name "pi/" tmp)) (exit 0) proxied)
      (cl-flet ((prepare (value)
                  (let (result)
                    (cl-letf (((symbol-function 'godel-models--run)
                               (lambda (_p _a callback &rest _) (funcall callback exit "")))
                              ((symbol-function 'godel-models-ensure-proxy)
                               (lambda (callback) (setq proxied t) (funcall callback t))))
                      (godel-agent-prepare value (lambda (ok &optional err) (setq result (or err ok)))))
                    result)))
        (let ((godel-pi-program "no-such-pi")) (should (string-match-p "isn't installed" (prepare "openai/x"))))
        (let ((godel-pi-program "true"))
          (should (string-match-p "no models.json" (prepare "anthropic/notdiamond")))
          (make-directory (expand-file-name "extensions" dir) t)
          (write-region "{}" nil (expand-file-name "models.json" dir) nil 'silent)
          (should (string-match-p "no notdiamond-marker.ts" (prepare "anthropic/notdiamond")))
          (write-region "" nil (expand-file-name "extensions/notdiamond-marker.ts" dir) nil 'silent)
          (setq exit 1)
          (should (string-match-p "no key for openai" (prepare "openai/x")))
          (setq exit 0)
          ;; OpenAI doesn't need the proxy; Claude does.
          (should (eq (prepare "openai/x") t))
          (should-not proxied)
          (should (eq (prepare "anthropic/notdiamond") t))
          (should proxied))))))

(ert-deftest godel-pi-test-address ()
  (let ((godel-proxy-address '("127.0.0.1" . 8082)))
    (should-not (godel-pi-address-problem "anthropic/notdiamond" "http://127.0.0.1:8082"))
    (should-not (godel-pi-address-problem "anthropic/claude-opus-5-5" "http://localhost:8082"))
    (should (string-match-p "api.anthropic.com"
                            (godel-pi-address-problem "anthropic/claude-opus-5-5" "https://api.anthropic.com")))
    (should (godel-pi-address-problem "anthropic/notdiamond" "http://127.0.0.1:9000"))
    (should-not (godel-pi-address-problem "openai/gpt-5.4" "https://api.openai.com/v1"))))

(ert-deftest godel-pi-test-trust ()
  "Asked only if the project has files Pi would run, once per repo if yes."
  (godel-pi-test-with-env
    (let* ((task (godel-pi-test-task tmp)) (worktree (plist-get task :worktree))
           (answer nil) (asked 0))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) (cl-incf asked) answer)))
        (should-not (godel-pi--trust task))
        (make-directory (expand-file-name ".pi" worktree))
        (should-not (godel-pi--trust task)) ; an empty .pi needs no trust
        (write-region "{}" nil (expand-file-name ".pi/settings.json" worktree) nil 'silent)
        (should (= asked 0))
        ;; No holds for this task.
        (should (eq (godel-pi--trust task) 'ignore))
        (should (eq (godel-pi--trust (godel-task-get (plist-get task :id))) 'ignore))
        (should (= asked 1))
        ;; Yes holds for the repo.
        (setq answer t)
        (let ((fresh (plist-put (copy-sequence task) :pi-trust nil)))
          (should (eq (godel-pi--trust fresh) 'approve))
          (should (eq (godel-pi--trust fresh) 'approve))
          (should (= asked 2)))))))

;;;; Sessions

(ert-deftest godel-pi-test-session-start-checks-model-and-address ()
  (godel-pi-test-with-env
    (let ((godel-status-session-start-functions '(godel-agent--on-session-start))
          (godel-proxy-address '("127.0.0.1" . 8082))
          (n 0) stopped sent)
      (cl-letf (((symbol-function 'godel-agent-stop) (lambda (_) (setq stopped t)))
                ((symbol-function 'godel-agent-when-ready) (lambda (_t _s callback) (funcall callback t)))
                ((symbol-function 'godel-agent-send) (lambda (_ text) (setq sent text))))
        (cl-flet ((start (model url)
                    (setq stopped nil sent nil)
                    (let* ((session (format "s%d" (cl-incf n)))
                           (id (plist-get (godel-task-create :title "T" :repo (godel-test-repo (expand-file-name "repo" tmp))
                                                             :harness 'pi :model "anthropic/notdiamond"
                                                             :expect-model "anthropic/notdiamond"
                                                             :session-id session :pending-prompt "Go")
                                          :id)))
                      (godel-status-event "SessionStart"
                                          (godel-test-payload `((session_id . ,session) (model . ,model) (base_url . ,url)
                                                                (transcript_path . "/t.jsonl"))))
                      (list (plist-get (godel-task-get id) :state) stopped sent))))
          (should (equal (start "anthropic/notdiamond" "http://127.0.0.1:8082") '(setting-up nil "Go")))
          (should (equal (start "openai/gpt-5.4" "http://127.0.0.1:8082") '(model-mismatch t nil)))
          (should (equal (start "anthropic/notdiamond" "https://api.anthropic.com") '(model-mismatch t nil))))))))

(ert-deftest godel-pi-test-status-events ()
  "The events only Pi sends, and its names for things."
  (godel-pi-test-with-env
    (let ((id (plist-get (godel-pi-test-task tmp) :id)))
      (cl-flet ((event (name &rest data)
                  (godel-status-event name (godel-test-payload (cons '(session_id . "sid") data)))
                  (let ((task (godel-task-get id))) (cons (plist-get task :state) (plist-get task :last-event)))))
        (should (equal (event "PreToolUse" '(tool_name . "read") '(tool_input . ((path . "src/app.py"))))
                       '(working . "read(app.py)")))
        (should (equal (event "PreToolUse" '(tool_name . "grep") '(tool_input . ((pattern . "foo") (path . "src"))))
                       '(working . "grep(foo)")))
        (should (equal (event "Notification" '(notification_type . "ui_prompt") '(message . "Really?"))
                       '(needs-attention . "Really?")))
        (should (eq (car (event "PromptAnswered")) 'working))
        (should (equal (event "Notification" '(notification_type . "error") '(message . "401"))
                       '(needs-attention . "401")))))))

(ert-deftest godel-pi-test-send-over-the-socket ()
  "The whole text arrives, and no terminal is involved."
  (godel-pi-test-with-env
    (let* ((task (godel-pi-test-task tmp))
           (inbox (godel-pi--new-inbox))
           (buffer (get-buffer-create (godel-pi-buffer-name task)))
           (text (concat "Line one\n/two — héllo\n" (make-string 200000 ?x)))
           (received "") server)
      (unwind-protect
          (progn
            (should (< (length inbox) 100))
            (should (= (file-modes (file-name-directory inbox)) #o700))
            (with-current-buffer buffer (setq godel-pi-inbox inbox))
            (should (eq (godel-agent-buffer task) buffer))
            (should-error (godel-agent-send task "too early") :type 'user-error)
            (let (ready)
              (godel-agent-when-ready task 5 (lambda (r) (setq ready r)))
              (should-not ready)
              (setq server (make-network-process
                            :name "inbox" :server t :family 'local :service inbox :noquery t :coding 'utf-8-unix
                            :filter (lambda (_ out) (setq received (concat received out)))))
              (should (godel-test-wait (lambda () ready))))
            (godel-agent-send task text)
            (should (godel-test-wait (lambda () (equal received text)))))
        (when server (delete-process server))
        (ignore-errors (delete-file inbox))
        (kill-buffer buffer)))))

;;;; Headless runs

(defun godel-pi-test-events (&rest messages)
  "JSON-mode output with an assistant message_end for each of MESSAGES."
  (concat "{\"type\":\"session\"}\n{\"type\":\"message_end\",\"message\":{\"role\":\"user\",\"content\":\"hi\"}}\n"
          (mapconcat (lambda (message)
                       (concat "{\"type\":\"message_end\",\"message\":" (json-encode (cons '(role . "assistant") message)) "}\n"))
                     messages "")
          "{\"type\":\"agent_settled\"}\n"))

(ert-deftest godel-pi-test-result ()
  "The last assistant message decides, and Claude's parsers read the result."
  (let ((tool '((content . [((type . "toolCall") (name . "read"))]) (stopReason . "toolUse"))))
    (should (equal (godel-reviewer-parse-briefing
                    (godel-pi-result (godel-pi-test-events
                                      tool '((content . [((type . "thinking") (thinking . "hm"))
                                                         ((type . "text") (text . "## Problem\nX — é"))])
                                             (stopReason . "stop")))))
                   "## Problem\nX — é"))
    (should (equal (godel-ship-parse-draft
                    (godel-pi-result (godel-pi-test-events
                                      '((content . [((type . "text") (text . "<commit>C</commit><pr-title>T</pr-title>"))])))))
                   '("C" "T" nil)))
    (should (equal (cadr (should-error (godel-reviewer-parse-briefing
                                        (godel-pi-result (godel-pi-test-events
                                                          tool '((content . []) (stopReason . "error")
                                                                 (errorMessage . "401 bad key")))))))
                   "401 bad key"))
    (should-error (godel-reviewer-parse-briefing (godel-pi-result "Error: no such model\n")))))

(ert-deftest godel-pi-test-review-runs-in-pi ()
  "A review on a Pi model of a task Claude wrote: Pi reviews, Claude briefs."
  (godel-pi-test-with-env
    (let* ((task (godel-test-briefed-task tmp)) (id (plist-get task :id))
           prepared author reviewer)
      (cl-letf (((symbol-function 'godel-notify) #'ignore)
                ((symbol-function 'godel-agent-prepare)
                 (lambda (value callback) (push value prepared) (funcall callback t)))
                ((symbol-function 'godel-models--run)
                 (lambda (program _args callback &rest _)
                   (setq author program)
                   (funcall callback 0 (godel-test-briefing-output "## Problem\nX"))))
                ((symbol-function 'godel-reviewer--stream)
                 (lambda (program args input env on-message on-exit)
                   (setq reviewer (list program args (godel-test-env-value env "ANTHROPIC_API_KEY")))
                   (should (string-match-p "## Problem" input))
                   (funcall on-message '((type . "tool_execution_start") (toolName . "read") (args . ((path . "a/b.py")))))
                   (should (equal (plist-get (godel-task-get id) :review-activity) "read(b.py)"))
                   (funcall on-exit 0 (godel-pi-test-events
                                       '((content . [((type . "text") (text . "<findings>[]</findings>"))])))))))
        (godel-reviewer-run (godel-task-get id) "anthropic/claude-haiku-5-5"))
      (should (equal prepared '("anthropic/claude-haiku-5-5")))
      (should (equal author godel-claude-program))
      (pcase-let ((`(,program ,args ,key) reviewer))
        (should (equal program godel-pi-program))
        (should (equal key "ant"))
        (should (member "--no-session" args))
        (should (equal (cadr (member "--tools" args)) "read,grep,find,ls"))
        (should-not (member "--session-id" args)))
      (should (equal (plist-get (godel-task-get id) :review-note) "0 findings (briefed by the author)")))))

;;;; Interface

(ert-deftest godel-pi-test-board-label ()
  (godel-pi-test-with-env
    (cl-flet ((label (&rest props) (godel-board--model-label props)))
      (should (equal (label :harness 'pi :model "openai/gpt-5.4" :effort "high") "Pi · GPT-5.4/high"))
      (should (equal (label :harness 'pi :model "anthropic/notdiamond" :effort "high") "Pi · Not Diamond/high"))
      ;; Nothing the board commonly shows is cut off.
      (dolist (text '("CC · Not Diamond/medium" "Pi · GPT-6.3 Astra/medium"))
        (should (<= (string-width text) godel-board--model-width)))
      (should (equal (label :model "notdiamond[1m]" :effort "high") "CC · Not Diamond/high")))))

(ert-deftest godel-pi-test-new-task-menu ()
  "h switches the menu to Pi and back: its models and its default.
The base branch stays."
  (godel-pi-test-with-env
    (let ((godel-new--repo (godel-test-repo (expand-file-name "repo" tmp)))
          (godel-new--harness 'claude)
          (args '("--base=dev" "--model=sonnet" "--effort=high"))
          offered)
      (cl-letf (((symbol-function 'transient-args) (lambda (_) args))
                ((symbol-function 'transient-setup) (lambda (_name _l _e &rest props) (setq args (plist-get props :value))))
                ((symbol-function 'godel-pi-installed-p) (lambda () t))
                ((symbol-function 'completing-read)
                 (lambda (_p choices &rest _) (setq offered choices) (car choices))))
        (cl-flet ((switch () (call-interactively #'godel-new-switch-harness)))
          (switch)
          (should (equal args '("--base=dev" "--model=anthropic/notdiamond" "--effort=medium")))
          (should (equal (plist-get (godel-new--args) :harness) 'pi))
          (should (equal (godel-new--read-model "" nil nil) "anthropic/notdiamond"))
          (should (= (length offered) 5))
          (switch)
          (should (equal args '("--base=dev" "--model=notdiamond[1m]" "--effort=medium")))
          (should-not (plist-get (godel-new--args) :harness))))
      (cl-letf (((symbol-function 'godel-pi-installed-p) #'ignore))
        (should-error (call-interactively #'godel-new-switch-harness) :type 'user-error)))))

(ert-deftest godel-pi-test-reviewer-picker-has-both ()
  (godel-pi-test-with-env
    (let (offered)
      (cl-letf (((symbol-function 'godel-pi-installed-p) (lambda () t))
                ((symbol-function 'completing-read)
                 (lambda (_p choices &rest _)
                   (setq offered choices)
                   (cl-find-if (lambda (c) (string-prefix-p "Pi · GPT-5.4" c)) choices))))
        (should (equal (godel-reviewer--read-model) "openai/gpt-5.4"))
        (should (cl-find-if (lambda (c) (string-prefix-p "Sonnet" c)) offered)))
      (let ((godel-reviewer-model "anthropic/notdiamond"))
        (should (equal (godel-reviewer-default-name) "Pi · Not Diamond"))))))

(ert-deftest godel-pi-test-restart-stays-in-its-harness ()
  "R offers the other harness's models only while there is no conversation."
  (godel-pi-test-with-env
    (let* ((task (godel-pi-test-task tmp :state 'stopped)) (id (plist-get task :id)) offered)
      (cl-letf (((symbol-function 'godel-pi-installed-p) (lambda () t))
                ((symbol-function 'godel-board--task) (lambda () (godel-task-get id)))
                ((symbol-function 'run-with-timer) #'ignore)
                ((symbol-function 'completing-read)
                 (lambda (prompt choices &rest _)
                   (if (string-prefix-p "Model" prompt)
                       (progn (setq offered choices) (car choices))
                     "low"))))
        (godel-board-restart)
        (should (= (length offered) (+ 5 (length (godel-models)))))
        (should (eq (godel-task-harness (godel-task-get id)) 'claude))
        (let ((transcript (expand-file-name "t.jsonl" tmp)))
          (write-region "x" nil transcript nil 'silent)
          (godel-task-update id :harness 'pi :model "openai/gpt-5.4" :transcript transcript))
        (godel-board-restart)
        (should (= (length offered) 5))
        (should (godel-task-pi-p (godel-task-get id)))))))

(ert-deftest godel-pi-test-no-log-without-the-proxy ()
  (godel-pi-test-with-env
    (let ((task (godel-pi-test-task tmp :model "google/gemini-3.5-flash")))
      (cl-letf (((symbol-function 'godel-board--workspace-task) (lambda () task)))
        (should (string-match-p "google" (cadr (should-error (godel-logs-toggle) :type 'user-error))))))))

(ert-deftest godel-pi-test-walkthrough-tools-know-pi ()
  "The review tools accept a Pi walkthrough of the task, not its author."
  (godel-pi-test-with-env
    (let* ((task (godel-pi-test-task tmp)) buffer)
      (cl-letf (((symbol-function 'claude-code-ide-mcp-server-get-session-context)
                 (lambda (&rest _) (list :project-dir (plist-get task :worktree) :buffer buffer))))
        (dolist (case `((,(godel-pi-buffer-name task "review") . t) (,(godel-pi-buffer-name task) . nil)))
          (setq buffer (get-buffer-create (car case)))
          (unwind-protect
              (if (cdr case)
                  (should (equal (plist-get (godel-reviewer--calling-task) :id) (plist-get task :id)))
                (should-error (godel-reviewer--calling-task)))
            (kill-buffer buffer)))))))

(ert-deftest godel-pi-test-layout ()
  "config.el shows a Pi task's session where it shows Claude's, and its
walkthrough on the right; other windows never replace either."
  (godel-test-with-claude-layout
    (let ((session (get-buffer-create (godel-pi-buffer-name task)))
          (walkthrough (get-buffer-create (godel-pi-buffer-name task "review"))))
      (with-current-buffer session (setq default-directory worktree))
      (claude-code-ide--display-buffer-in-side-window walkthrough)
      (should (eq (window-parameter (get-buffer-window walkthrough) 'window-side) 'right))
      (should (my/claude-code-side-session-window-p (get-buffer-window walkthrough)))
      (delete-window (get-buffer-window walkthrough))
      (claude-code-ide--display-buffer-in-side-window session)
      (should (equal (godel-test-layout-names)
                     (list (buffer-name sidebar-buffer) (buffer-name session) (buffer-name magit-buffer))))
      (should (godel-agent-session-window-p (get-buffer-window session)))
      (should (eq (godel-agent-content-window) magit)))))

(provide 'godel-pi-test)
;;; godel-pi-test.el ends here
