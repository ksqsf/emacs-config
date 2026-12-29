;;; -*- lexical-binding: t; -*-

;;
;; Fundamental AI settings and stuff
;;

(use-package gptel
  :bind (("C-h RET" . gptel-send)  ;; C-u C-h RET for gptel-menu
         ("C-h C-h" . gptel))
  :init
  (defun openai-api-key ()
    (require 'gptel)
    (gptel-api-key-from-auth-source "api.openai.com"))

  (defun deepseek-api-key ()
    (require 'gptel)
    (gptel-api-key-from-auth-source "api.deepseek.com"))

  (defun anthropic-api-key ()
    (require 'gptel)
    (gptel-api-key-from-auth-source "api.anthropic.com"))

  (defun tavily-api-key ()
    (require 'gptel)
    (gptel-api-key-from-auth-source "api.tavily.com"))

  (defun gemini-api-key ()
    (require 'gptel)
    (gptel-api-key-from-auth-source "generativelanguage.googleapis.com"))

  (defun openrouter-api-key ()
    (require 'gptel)
    (gptel-api-key-from-auth-source "api.openrouter.ai"))

  (defun ksqsf-api-key ()
    (require 'gptel)
    (gptel-api-key-from-auth-source "api.ksqsf.moe"))
  (defun cosmobot-token ()
    (require 'gptel)
    (gptel-api-key-from-auth-source "agent.ksqsf.moe"))

  :config
  (setq-default gptel-directives
                '((+default . "Respond in org-mode. Be terse, to the point, and helpful. Do not offer unprompted advice or clarifications.")))

  ;; Gemini
  (gptel-make-gemini "Gemini"
    :stream t
    :key #'gemini-api-key)

  ;; DeepSeek
  (gptel-make-deepseek "DeepSeek"
    :stream t
    :key #'deepseek-api-key)

  ;; Anthropic
  (gptel-make-anthropic "Claude"
    :stream t
    :key #'anthropic-api-key)

  ;; OpenRouter
  (gptel-make-openai "OpenRouter"
    :host "openrouter.ai"
    :endpoint "/api/v1/chat/completions"
    :stream t
    :key #'openrouter-api-key
    :models '((moonshotai/kimi-k2.6
               :capabilities (media tool json url))
              google/gemini-3.1-pro-preview
              anthropic/claude-sonnet-4.6
              anthropic/claude-opus-4.6
              openai/gpt-5.5
              (deepseek/deepseek-v4-pro
               :capabilities (media tool json url))
              (deepseek/deepseek-v4-flash
               :capabilities (media tool json url))))

  ;; My own API endpoint
  (gptel-make-openai "Ksqsf"
    :host "api.ksqsf.moe"
    :endpoint "/v1/chat/completions"
    :stream t
    :key #'ksqsf-api-key)

  ;; Copilot
  (gptel-make-gh-copilot "Copilot")

  ;; Default backend and model
  (setopt gptel-model 'gpt-6-astra
          gptel-backend (cdr (assoc "Ksqsf" gptel--known-backends))
          gptel-default-mode (if (fboundp 'markdown-ts-mode)
                                 'markdown-ts-mode
                               'markdown-mode))

  (gptel-make-tool
   :name "create_python_repl"
   :function (lambda ()
               (run-python nil t)
               (pop-to-buffer (python-shell-get-buffer)))
   :description "Create a new python repl for this session"
   :args nil
   :category "emacs")

  (gptel-make-tool
   :name "send_python_to_repl"
   :function (lambda (code)
               (python-shell-send-string code))
   :args (list '(:name "code"
                       :type string
                       :description "python code to execute"))
   :description "Send some python code to the python repl for this session and execute it"
   :category "emacs")

  (gptel-make-tool
   :category "web"
   :name "search"
   :async t
   :function (lambda (cb keyword)
               (tavily-search-async cb keyword))
   :description "Search the Internet; If you used any search results, be sure to include the references in your response."
   :args (list '(:name "keyword"
                       :type string
                       :description "The keyword to search")))

  (gptel-make-tool
   :category "web"
   :name "fetch_url_text"
   :async t
   :description "Fetch the Markdown contents from an HTML page specified by its URL"
   :args (list '(:name "url"
                       :type string
                       :description "The url of the web page"))
   :function (lambda (cb url)
               (fetch-url-text-async cb url))))

(use-package llm
  :demand t
  :config
  (setq llm-warn-on-nonfree nil)        ; Thanks, but there is no "truly free" models.
  (require 'llm-openai)
  (setq +llm-small-model
        (make-llm-openai-compatible
         :url "https://api.ksqsf.moe/v1"
         :key #'ksqsf-api-key
         :chat-model "gpt-5.6-luna"))
  (setq +llm-smart-model
        (make-llm-openai-compatible
         :url "https://api.ksqsf.moe/v1"
         :key #'ksqsf-api-key
         :chat-model "gpt-5.6-sol")))


;;
;; Agentic coding stuff
;;

(defun +with-editor-maybe-enable ()
  "Enable `with-editor-mode' in emacsclient buffers.
emacsclient does not pass its environment to the server, so
with-editor cannot tell which clients it launched and never enables
the mode for them itself.  Enable it for fresh client buffers, giving
C-c C-c to finish and C-c C-k to cancel."
  ;; Only buffers the server created: those are killed when done.
  ;; `with-editor-mode' is permanent-local and cannot be turned off
  ;; cleanly (disabling it re-adds its kill-buffer guard), and on a
  ;; buffer that outlives its client, cancel deletes the file.
  (when (and server-buffer-clients
             (not server-existing-buffer)
             server-kill-new-buffers
             (require 'with-editor nil t)
             (not with-editor-mode))
    (with-editor-mode 1)))

(add-hook 'server-switch-hook #'+with-editor-maybe-enable)

(defun +ai-terminal (command resume-arg arg)
  "Open COMMAND in a project terminal that closes on exit.
ARG is the raw prefix: C-u starts fresh; C-u C-u adds RESUME-ARG.
While `wingman-mode' is on, the agent works through this Emacs."
  (require 'ghostel)
  (require 'with-editor)
  (require 'wingman)
  (let* ((project (project-current t))
         (args (wingman-agent-arguments command))
         (default-directory (project-root project))
         (ghostel-buffer-name (format "*%s-%s*" (project-name project) command))
         (ghostel-shell (if (equal arg '(16)) "/bin/sh" (if args (cons command args) command)))
         ;; Let with-editor export $EDITOR (emacsclient + socket).
         (ghostel-pre-spawn-hook (append ghostel-pre-spawn-hook
                                         '(with-editor-export-editor)))
         ;; Emacs may carry proxy vars (see `proxy'); agents should
         ;; see the same network as a plain shell.
         (process-environment
          (append (list (concat "WINGMAN_SOCKET=" (expand-file-name (wingman-mcp-socket))))
                  '("http_proxy" "https_proxy" "all_proxy"
                    "HTTP_PROXY" "HTTPS_PROXY" "ALL_PROXY")
                  process-environment)))
    (with-current-buffer (ghostel arg)
      (setq-local ghostel-kill-buffer-on-exit t
                  ghostel-set-title-function nil)
      (when (equal arg '(16))
        (ghostel-send-string (format "exec %s %s\n"
                                     (mapconcat #'shell-quote-argument (cons command args) " ")
                                     resume-arg))))))

(defun +codex (&optional arg)
  "Switch to this project's Codex buffer, or start one.
With C-u, start a new session; with C-u C-u, pick a session to resume."
  (interactive "P")
  (+ai-terminal "codex" "resume" arg))

(defun +claude (&optional arg)
  "Create or switch to this project's Claude Code.
With C-u, start a new session; with C-u C-u, pick a session to resume."
  (interactive "P")
  (+ai-terminal "claude" "--resume" arg))

(defun +agy (&optional arg)
  "Switch to this project's Antigravity buffer, or start one.
With C-u, start a new session; with C-u C-u, continue the most
recent conversation (agy has no resume picker)."
  (interactive "P")
  (+ai-terminal "agy" "--continue" arg))

(defun vibe-config ()
  "Start a new Claude Code session in `user-emacs-directory'."
  (interactive)
  (let ((default-directory user-emacs-directory))
    (+claude '(4))))

(defun +pi (&optional arg)
  "Switch to this project's Pi buffer, or start one.
With C-u, start a new session; with C-u C-u, pick a session to resume."
  (interactive "P")
  (require 'ghostel)
  (let ((ghostel-environment
         (append '("PI_TELEMETRY=0" "PI_OFFLINE=1" "PI_SKIP_VERSION_CHECK=1") ghostel-environment)))
    (+ai-terminal "pi" "--resume" arg)))

(keymap-set project-prefix-map "h" '+pi)

(use-package codex-ide
  :load-path "lisp/codex-ide"
  :bind (("C-h ;" . codex-ide-menu)
         ("C-h C-c" . codex-ide-menu))
  :config
  ;; rendering streamed chunks causes excessive loads on the gc.
  (setq codex-ide-renderer-render-markdown-during-streaming nil))

(use-package wingman
  :load-path "lisp/wingman"
  :commands (wingman-mode wingman-timeline wingman-shell)
  :bind-keymap ("C-c w" . wingman-command-map)
  :custom
  (wingman-explain-function #'+wingman-explain))


;;
;; Chat/Agent interface
;;

(use-package chatgpt-shell
  :commands (chatgpt-shell)
  :custom
  (chatgpt-shell-anthropic-key #'anthropic-api-key)
  (chatgpt-shell-openai-key #'openai-api-key)
  (chatgpt-shell-deepseek-key #'deepseek-api-key))

(use-package agent-shell
  :defer t
  :config
  (defun +agent-shell-cosmobot-config ()
    (agent-shell-make-agent-config
     :identifier 'cosmobot
     :mode-line-name "Cosmobot"
     :buffer-name "Cosmobot"
     :shell-prompt "cosmobot> "
     :shell-prompt-regexp "cosmobot> "
     :client-maker
     (lambda (buffer)
       (agent-shell--make-acp-client
        :command "websocat"
        :command-params
        `(,(format "-H=Authorization: Bearer %s" (cosmobot-token))
          "ws://git.ksqsf.moe:38766/acp")
        :context-buffer buffer))))
  (add-to-list 'agent-shell-agent-configs
               (+agent-shell-cosmobot-config)))



;;
;; Utilities for tools
;;

(defun tavily-search-async (callback query &optional search-depth max-results)
  "Perform a search using the Tavily API and return results as JSON string.
API-KEY is your Tavily API key.
QUERY is the search query string.
Optional SEARCH-DEPTH is either \"basic\" (default) or \"advanced\".
Optional MAX-RESULTS is the maximum number of results (default 5)."
  (require 'plz)
  (let* ((plz-curl-default-args (cons "-k" plz-curl-default-args))
         (url "https://api.tavily.com/search")
         (search-depth (or search-depth "basic"))
         (max-results (or max-results 5))
         (request-data
          `(("api_key" . ,(tavily-api-key))
            ("query" . ,query)
            ("search_depth" . ,search-depth)
            ("max_results" . ,max-results))))
    (plz 'post url
      :headers '(("Content-Type" . "application/json"))
      :body (json-encode request-data)
      :as 'string
      :then (lambda (result) (funcall callback result)))))

(defun fetch-url-text (url)
  "Fetch text content from URL."
  (require 'plz)
  (require 'shr)
  (let ((plz-curl-default-args (cons "-k" plz-curl-default-args)))
    (plz 'get url
      :as 'string
      :timeout 5
      :then (lambda (html)
              (with-temp-buffer
                (insert html)
                (shr-render-region (point-min) (point-max))
                (shr-link-to-markdown)
                (buffer-substring-no-properties (point-min) (point-max))))
      :else (lambda (error)
              (format "Error fetching URL: %s" error)))))

(defun fetch-url-text-async (callback url)
  "Fetch text content from URL."
  (require 'plz)
  (require 'shr)
  (let ((plz-curl-default-args (cons "-k" plz-curl-default-args)))
    (plz 'get url
      :as 'string
      :timeout 5
      :then (lambda (html)
              (with-temp-buffer
                (insert html)
                (shr-render-region (point-min) (point-max))
                (shr-link-to-markdown)
                (funcall callback (buffer-substring-no-properties (point-min) (point-max)))))
      :else (lambda (error)
              (funcall callback (format "Error fetching URL: %s" error))))))

(defun shr-link-to-markdown ()
  "Replace all shr-link in the current buffer to markdown format"
  (goto-char (point-min))
  (while (setq prop (text-property-search-forward 'shr-url))
    (let* ((start (prop-match-beginning prop))
           (end (prop-match-end prop))
           (text (buffer-substring-no-properties start end))
           (link (prop-match-value prop)))
      (delete-region start end)
      (goto-char start)
      (insert (format "[%s](%s)" text link)))))


;;
;; Hide reasoning blocks in gptel
;;

(add-to-list 'hs-special-modes-alist
             '(markdown-mode
               "``` reasoning"
               "```"
               nil
               nil))
(add-hook 'markdown-mode-hook #'hs-minor-mode)


;;
;; Proofread
;;

(defun +proofread ()
  "Proofread the current buffer and try to check it for you."
  (interactive)
  (let ((orig-buf (current-buffer)))
    (split-window-right)
    (other-window 1)
    (with-current-buffer (get-buffer-create "*Proofread*")
      (erase-buffer)
      (markdown-mode)
      (gptel-mode)
      (insert "Read this buffer and check for any errors, be it grammar, vocabulary,
inaccuracies, logic, or even bugs in code.  Check everything that others
can see, including attachments or referenced files/documents.\n\n\n")
      (insert-buffer orig-buf)
      (goto-char (point-max))
      (switch-to-buffer "*Proofread*")
      (gptel-send))))

(provide 'prelude-ai)
