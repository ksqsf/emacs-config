;;; lifestream-terminal.el --- Terminals for Lifestream  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  ksqsf

;; Author: ksqsf <i@ksqsf.moe>
;; Keywords: convenience, terminals

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; `lifestream-terminal-mode' adds terminals (shell, eshell, term, vterm,
;; eat, ghostel...), one document per project, and coding agents that run in
;; them, such as Claude Code.  Claude Code gets one document per session,
;; other agents one per project.
;;
;; An event is recorded when you press RET.  What you typed and what was
;; printed are never stored.

;;; Code:

(require 'lifestream)

(defcustom lifestream-terminal-modes
  '(shell-mode eshell-mode term-mode vterm-mode eat-mode ghostel-mode
               mistty-mode)
  "Major modes of terminal buffers to record."
  :group 'lifestream
  :type '(repeat symbol))

(defcustom lifestream-terminal-agents
  '("claude" "codex" "gemini" "opencode" "aider" "goose" "amp" "pi"
    "copilot" "cursor-agent")
  "Names of programs that are coding agents."
  :group 'lifestream
  :type '(repeat string))

(defcustom lifestream-terminal-function #'lifestream-terminal-shell
  "Function to start a new terminal in `default-directory'.
Called without arguments, it must return the terminal's buffer."
  :group 'lifestream
  :type 'function)

(defun lifestream-terminal-shell ()
  "Start a new \\[shell] in `default-directory' and return its buffer."
  (save-window-excursion
    (shell (generate-new-buffer-name "*shell*"))))

(defconst lifestream-terminal--interpreters
  '("node" "bun" "deno" "npm" "npx" "python" "python3" "uv" "uvx" "sh" "bash")
  "Programs whose arguments may name the agent that is really running.")

(defun lifestream-terminal--agent (attributes)
  "Return the agent program in process ATTRIBUTES, or nil."
  (let* ((args (split-string (or (alist-get 'args attributes) "") " " t))
         (names (delq nil (list (alist-get 'comm attributes) (car args)))))
    (when (and args (member (file-name-nondirectory (car args))
                            lifestream-terminal--interpreters))
      (setq names (append names
                          (take 2 (seq-remove
                                   (lambda (arg) (string-prefix-p "-" arg))
                                   (cdr args))))))
    (seq-some (lambda (name)
                (car (member (file-name-nondirectory name)
                             lifestream-terminal-agents)))
              names)))

(defun lifestream-terminal--foreground-process ()
  "Return the PID of the foreground process of this terminal, or nil."
  (when-let* ((process (get-buffer-process (current-buffer)))
              ((eq (process-type process) 'real)))
    (let ((child (ignore-errors (process-running-child-p process))))
      (if (integerp child) child (process-id process)))))

(defun lifestream-terminal--claude-session (pid)
  "Return (ID . NAME) of the Claude Code session of process PID, or nil.
This reads a file that Claude Code keeps for its own use, so it may stop
working; sessions are then identified by project."
  (ignore-errors
    (let ((data (with-temp-buffer
                  (insert-file-contents
                   (expand-file-name
                    (format "sessions/%d.json" pid)
                    (or (getenv "CLAUDE_CONFIG_DIR") "~/.claude")))
                  (json-parse-buffer :object-type 'alist :null-object nil))))
      (when (and (eql pid (alist-get 'pid data))
                 (stringp (alist-get 'sessionId data)))
        (cons (alist-get 'sessionId data) (alist-get 'name data))))))

(defun lifestream-terminal--describe ()
  "Describe the terminal in the current buffer, or the agent running in it.
IDs have the form PROGRAM:SESSION, or \"shell:DIRECTORY\"."
  (when (and (derived-mode-p lifestream-terminal-modes)
             (not (file-remote-p default-directory)))
    (let* ((pid (lifestream-terminal--foreground-process))
           (agent (and pid (lifestream-terminal--agent
                            (process-attributes pid)))))
      (if agent
          (pcase-let* ((`(,session . ,name)
                        (and (equal agent "claude")
                             (lifestream-terminal--claude-session pid)))
                       (document (lifestream-agent-document
                                  agent session name)))
            (plist-put document :id
                       (concat agent ":" (plist-get document :id))))
        (let ((root (lifestream-project-directory)))
          (list :id (concat "shell:" root)
                :file root
                :title (concat "terminal · " (file-name-nondirectory
                                              (directory-file-name root)))))))))

(defun lifestream-terminal--input ()
  "Describe the terminal in the current buffer if RET was pressed.
Keys are the only thing that all terminal packages have in common."
  (when (memq last-command-event '(?\r return))
    (lifestream-terminal--describe)))

(defun lifestream-terminal--open (id directory)
  "Return the buffer of the terminal or agent with ID.
If there is none, start a terminal in DIRECTORY.  For a Claude Code
session, also put the command that resumes it in the kill ring."
  (or (cl-find-if (lambda (buffer)
                    (with-current-buffer buffer
                      (equal id (plist-get
                                 (ignore-errors (lifestream-terminal--describe))
                                 :id))))
                  (buffer-list))
      (let ((default-directory directory))
        (unless (file-directory-p directory)
          (user-error "No longer exists: %s" (abbreviate-file-name directory)))
        (prog1 (funcall lifestream-terminal-function)
          (when (string-match "\\`claude:\\([^/].*\\)" id)
            (kill-new (concat "claude --resume "
                              (shell-quote-argument (match-string 1 id))))
            (message "This session is not open; yank to run: %s"
                     (current-kill 0 t)))))))

;;;###autoload (autoload 'lifestream-terminal-mode "lifestream-terminal" nil t)
(lifestream-defprovider terminal
  "Add terminals, and coding agents running in them, to Lifestream."
  :kind "terminal"
  :glyph "❯"
  :events '((pre-command-hook "input" lifestream-terminal--input))
  :describe-buffer #'lifestream-terminal--describe
  :open #'lifestream-terminal--open)

(provide 'lifestream-terminal)
;;; lifestream-terminal.el ends here
