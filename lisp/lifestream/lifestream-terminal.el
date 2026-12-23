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
;; them, such as Claude Code.
;;
;; An event is recorded when you press RET.  What you typed and what was
;; printed are never stored.
;;
;; Agents that keep logs, see `lifestream-agent-logs', get one document per
;; session.  All their sessions are shown, also those from before or outside
;; of Emacs.  Other agents get one document per project.

;;; Code:

(require 'lifestream)
(require 'lifestream-agent-logs)

(defcustom lifestream-terminal-modes
  '(shell-mode eshell-mode term-mode vterm-mode eat-mode ghostel-mode
               mistty-mode)
  "Major modes of terminal buffers to record."
  :group 'lifestream
  :type '(repeat symbol))

(defcustom lifestream-terminal-agents
  '("claude" "codex" "gemini" "opencode" "aider" "goose" "amp" "pi"
    "copilot" "cursor-agent" "agy")
  "Names of programs that are coding agents."
  :group 'lifestream
  :type '(repeat string))

(defcustom lifestream-terminal-function #'lifestream-terminal-shell
  "Function to start a new terminal in `default-directory'.
Called without arguments, it must return the terminal's buffer."
  :group 'lifestream
  :type '(choice (function-item lifestream-terminal-shell)
                 (function-item lifestream-terminal-ghostel)
                 function))

(defun lifestream-terminal-shell ()
  "Start a new \\[shell] in `default-directory' and return its buffer."
  (save-window-excursion
    (shell (generate-new-buffer-name "*shell*"))))

(declare-function ghostel "ghostel" (&optional arg))
(declare-function ghostel-send-string "ghostel" (string &optional raw))

(defun lifestream-terminal-ghostel ()
  "Start a new Ghostel terminal in `default-directory' and return its buffer."
  (require 'ghostel)
  (save-window-excursion
    ;; Without an argument, it would switch to an existing one.
    (ghostel '(4))))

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
  "Return the ID of the Claude Code session of process PID, or nil.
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
        (alist-get 'sessionId data)))))

(defun lifestream-terminal--session (program pid attributes)
  "Return the ID of the session of PROGRAM in process PID, or nil.
ATTRIBUTES are those of the process."
  (or (and (equal program "claude")
           (lifestream-terminal--claude-session pid))
      (lifestream-agent-logs-running
       program
       (or (file-symlink-p (format "/proc/%d/cwd" pid))
           (expand-file-name default-directory))
       (float-time (alist-get 'start attributes)))))

(defun lifestream-terminal--describe ()
  "Describe the terminal in the current buffer, or the agent running in it.
IDs have the form PROGRAM:SESSION, or \"shell:DIRECTORY\"."
  (when (and (derived-mode-p lifestream-terminal-modes)
             (not (file-remote-p default-directory)))
    (let* ((pid (lifestream-terminal--foreground-process))
           (attributes (and pid (process-attributes pid)))
           (agent (and pid (lifestream-terminal--agent attributes))))
      (if agent
          (let ((session (lifestream-terminal--session agent pid attributes)))
            ;; A new session may have no log yet.  It will have one soon.
            (when (or session (null (lifestream-agent-logs--files agent)))
              (lifestream-terminal--agent-document
               agent session
               (and session (lifestream-agent-logs-find-name agent session)))))
        (let ((root (lifestream-project-directory)))
          (list :id (concat "shell:" root)
                :file root
                :title (concat "terminal · " (file-name-nondirectory
                                              (directory-file-name root)))))))))

(defun lifestream-terminal--agent-document (program session name)
  "Describe the SESSION of the agent PROGRAM in `default-directory'.
NAME is its title; both may be nil."
  (let ((document (lifestream-agent-document program session name)))
    (plist-put document :id (concat program ":" (plist-get document :id)))))

(defun lifestream-terminal--elsewhere ()
  "Return a hash table with the IDs of sessions that belong to agent-shell.
It runs the same agents, with the same sessions."
  (let ((ids (make-hash-table :test #'equal)))
    (pcase-dolist (`(,key) (sqlite-select
                            (lifestream--db)
                            "SELECT key FROM documents
                             WHERE key LIKE 'agent-shell:%'"))
      (puthash (string-remove-prefix "agent-shell:" key) t ids))
    ids))

(defun lifestream-terminal--session-document (session)
  "Describe SESSION, a `lifestream-agent-session'."
  (let* ((directory (lifestream-agent-session-directory session))
         ;; If it is gone, do not look for its project.
         (project-find-functions (and (file-directory-p directory)
                                      project-find-functions))
         (default-directory directory)
         (program (lifestream-agent-session-program session))
         (id (lifestream-agent-session-id session)))
    (lifestream-terminal--agent-document
     program id
     (lifestream-agent-logs-name program id
                                 (lifestream-agent-session-log session)))))

(defun lifestream-terminal--past (end limit directory)
  "Return the last LIMIT agent sessions before END, in DIRECTORY if non-nil."
  (let ((elsewhere (lifestream-terminal--elsewhere)) sessions)
    (pcase-dolist (`(,program . ,_) lifestream-agent-logs)
      (dolist (session (lifestream-agent-logs-sessions program))
        (when (and (<= (lifestream-agent-session-start session) end)
                   (or (not directory)
                       (string-prefix-p
                        directory (lifestream-agent-session-directory session)))
                   (not (gethash (lifestream-agent-session-id session) elsewhere)))
          ;; What happened between start and end is not known.
          (push (cons (if (<= (lifestream-agent-session-end session) end)
                          (lifestream-agent-session-end session)
                        (lifestream-agent-session-start session))
                      session)
                sessions))))
    (mapcar (pcase-lambda (`(,time . ,session))
              (append (list :time time :recorded t)
                      (lifestream-terminal--session-document session)))
            (take limit (sort sessions (lambda (a b) (> (car a) (car b))))))))

(defun lifestream-terminal--search (words directory)
  "Return jobs that search the agent sessions in DIRECTORY for WORDS."
  (lifestream-agent-logs-search
   words directory
   (lambda (session)
     (append (list :time (lifestream-agent-session-end session) :recorded t)
             (lifestream-terminal--session-document session)))))

(defun lifestream-terminal--input ()
  "Describe the terminal in the current buffer if RET was pressed.
Keys are the only thing that all terminal packages have in common."
  (when (memq last-command-event '(?\r return))
    (lifestream-terminal--describe)))

(defun lifestream-terminal--type (buffer command)
  "Type COMMAND in the terminal BUFFER, without running it."
  (with-current-buffer buffer
    (cond ((derived-mode-p 'comint-mode)
           (goto-char (point-max))
           (insert command))
          ((derived-mode-p 'ghostel-mode)
           (ghostel-send-string command))
          ((get-buffer-process buffer)
           (process-send-string (get-buffer-process buffer) command)))))

(defun lifestream-terminal--open (id directory)
  "Return the buffer of the terminal or agent with ID.
If there is none, start a terminal in DIRECTORY.  For an agent whose
sessions can be resumed, also type the command to do so."
  (or (cl-find-if (lambda (buffer)
                    (with-current-buffer buffer
                      (equal id (plist-get
                                 (ignore-errors (lifestream-terminal--describe))
                                 :id))))
                  (buffer-list))
      (let* ((session (and (string-match "\\`\\([^:]+\\):\\([^/].*\\)" id)
                           (list (match-string 1 id) (match-string 2 id))))
             (command (and session
                           (apply #'lifestream-agent-logs-resume-command session)))
             ;; Claude Code finds a session only where it was started, and
             ;; DIRECTORY is the root of the project.
             (directory (or (and command
                                 (apply #'lifestream-agent-logs-directory session))
                            directory))
             (default-directory directory))
        (unless (file-directory-p directory)
          (user-error "No longer exists: %s" (abbreviate-file-name directory)))
        (let ((buffer (funcall lifestream-terminal-function)))
          (when (and command (bufferp buffer))
            (lifestream-terminal--type buffer command)
            (message "This session is not open; press RET to resume it"))
          buffer))))

;;;###autoload (autoload 'lifestream-terminal-mode "lifestream-terminal" nil t)
(lifestream-defprovider terminal
  "Add terminals, and coding agents running in them, to Lifestream."
  :kind "terminal"
  :glyph "❯"
  :events '((pre-command-hook "input" lifestream-terminal--input))
  :describe-buffer #'lifestream-terminal--describe
  :past #'lifestream-terminal--past
  :search #'lifestream-terminal--search
  :open #'lifestream-terminal--open)

(provide 'lifestream-terminal)
;;; lifestream-terminal.el ends here
