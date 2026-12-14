;;; lifestream-agent-logs.el --- Find the sessions of coding agents  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  ksqsf

;; Author: ksqsf <i@ksqsf.moe>
;; Keywords: convenience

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

;; Coding agents keep a log of each session.  This library finds them, so
;; that `lifestream-terminal-mode' can show all sessions, wherever they were
;; run.  It is not a provider itself.
;;
;; Of a log, only the beginning is read, for the directory and the time that
;; the session started.  The session was last active when the log was last
;; written.  These are files that the agents keep for their own use, so
;; future versions of them may need changes here.

;;; Code:

(require 'lifestream)
(require 'parse-time)

(defcustom lifestream-agent-logs
  '(("claude" :home "~/.claude" :variable "CLAUDE_CONFIG_DIR"
     :pattern "projects/*/*.jsonl"
     :resume "claude --resume %s")
    ("codex" :home "~/.codex" :variable "CODEX_HOME"
     :pattern "sessions/*/*/*/rollout-*.jsonl"
     :skip "\"source\":{\"subagent\""
     :resume "codex resume %s")
    ("pi" :home "~/.pi/agent" :variable "PI_CODING_AGENT_DIR"
     :pattern "sessions/*/*.jsonl"
     :resume "pi --session %s"))
  "Where coding agents keep the logs of their sessions.
Each element is a program name, followed by these properties:

  :home      directory of the program's files
  :variable  environment variable that overrides :home
  :pattern   wildcard pattern for the logs, relative to that directory;
             their names must end in the session ID, a UUID, and \".jsonl\"
  :skip      regexp; leave out logs that match it near the beginning
  :resume    shell command to resume a session, with %s for its ID"
  :group 'lifestream
  :type '(alist :key-type string :value-type plist))

(cl-defstruct (lifestream-agent-session (:copier nil))
  "A session of a coding agent.  START and END are times, as floats."
  program id directory start end log)

(defvar lifestream-agent-logs--cache (make-hash-table :test #'equal)
  "Map from logs to (DIRECTORY . START), or to `skip'.
The beginning of a log does not change.")

(defun lifestream-agent-logs--files (program)
  "Return the logs of PROGRAM."
  (when-let* ((properties (cdr (assoc program lifestream-agent-logs))))
    (let ((variable (plist-get properties :variable)))
      (file-expand-wildcards
       (expand-file-name (plist-get properties :pattern)
                         (or (and variable (getenv variable))
                             (plist-get properties :home)))
       t))))

(defun lifestream-agent-logs--string (key)
  "Return the first string value of KEY in the current buffer, or nil."
  (goto-char (point-min))
  (when (re-search-forward
         (format "\"%s\" ?: ?\\(\"\\(?:[^\"\\]\\|\\\\.\\)*\"\\)" key) nil t)
    (ignore-errors
      (json-parse-string (match-string 1)))))

(defun lifestream-agent-logs--read (log skip)
  "Read the beginning of LOG.  SKIP is as in `lifestream-agent-logs'.
Return (DIRECTORY . START), or `skip', or nil if there is nothing yet."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((case-fold-search nil) directory start)
      (cl-loop for size in '(8192 65536 1048576)
               until (and directory start)
               do (erase-buffer)
               (insert-file-contents-literally log nil 0 size)
               (setq directory (lifestream-agent-logs--string "cwd")
                     start (lifestream-agent-logs--string "timestamp")))
      (goto-char (point-min))
      (cond ((and skip (re-search-forward skip (min 4096 (point-max)) t)) 'skip)
            ((and directory start)
             (cons (file-name-as-directory directory)
                   (float-time (parse-iso8601-time-string start))))))))

(defun lifestream-agent-logs-sessions (program)
  "Return all sessions of PROGRAM that have a log, in any order."
  (let ((skip (plist-get (cdr (assoc program lifestream-agent-logs)) :skip)))
    (cl-loop
     for log in (lifestream-agent-logs--files program)
     for id = (and (string-match "\\([0-9a-f-]\\{36\\}\\)\\.jsonl\\'" log)
                   (match-string 1 log))
     for head = (and id (with-memoization
                            (gethash log lifestream-agent-logs--cache)
                          (ignore-errors (lifestream-agent-logs--read log skip))))
     for attributes = (and (consp head) (file-attributes log))
     when attributes
     collect (make-lifestream-agent-session
              :program program :id id
              :directory (car head) :start (cdr head)
              :end (float-time (file-attribute-modification-time attributes))
              :log log))))

(defun lifestream-agent-logs-running (program directory start)
  "Return the ID of the session that PROGRAM is running, or nil.
DIRECTORY is where the program was started, at time START.  The programs do
not tell, so take the last active one there.  This can be wrong if the same
program runs twice in the same directory."
  (let (best)
    (dolist (session (lifestream-agent-logs-sessions program))
      (when (and (equal (lifestream-agent-session-directory session)
                        (file-name-as-directory directory))
                 (>= (lifestream-agent-session-end session) start)
                 (or (null best)
                     (> (lifestream-agent-session-end session)
                        (lifestream-agent-session-end best))))
        (setq best session)))
    (and best (lifestream-agent-session-id best))))

(defun lifestream-agent-logs-title (session)
  "Return the title of SESSION if `lifestream-agent-titles' is non-nil."
  (when (and lifestream-agent-titles
             (equal (lifestream-agent-session-program session) "claude"))
    (with-temp-buffer
      (let* ((log (lifestream-agent-session-log session))
             (size (file-attribute-size (file-attributes log)))
             (coding-system-for-read 'utf-8-unix))
        (insert-file-contents log nil (max 0 (- size 65536)) size)
        (goto-char (point-max))
        (when (re-search-backward
               "\"aiTitle\":\\(\"\\(?:[^\"\\]\\|\\\\.\\)*\"\\)" nil t)
          (ignore-errors (json-parse-string (match-string 1))))))))

(defun lifestream-agent-logs-resume-command (program id)
  "Return the shell command to resume the session of PROGRAM with ID, or nil."
  (when-let* ((command (plist-get (cdr (assoc program lifestream-agent-logs))
                                  :resume)))
    (format command (shell-quote-argument id))))

(provide 'lifestream-agent-logs)
;;; lifestream-agent-logs.el ends here
