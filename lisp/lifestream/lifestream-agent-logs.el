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
;; the session started, and the end, for its name.  The session was last active when the log was last
;; written.  These are files that the agents keep for their own use, so
;; future versions of them may need changes here.

;;; Code:

(require 'lifestream)
(require 'parse-time)

(defcustom lifestream-agent-logs
  '(("claude" :home "~/.claude" :variable "CLAUDE_CONFIG_DIR"
     :pattern "projects/*/*.jsonl"
     :names ("\"customTitle\":" "\"agentName\":" "\"aiTitle\":")
     :resume "claude --resume %s")
    ("codex" :home "~/.codex" :variable "CODEX_HOME"
     :pattern "sessions/*/*/*/rollout-*.jsonl"
     :skip "\"source\":{\"subagent\""
     :index "session_index.jsonl"
     :resume "codex resume %s")
    ("pi" :home "~/.pi/agent" :variable "PI_CODING_AGENT_DIR"
     :pattern "sessions/*/*.jsonl"
     :names ("\"type\":\"session_info\"[^\n]*?\"name\":")
     :resume "pi --session %s"))
  "Where coding agents keep the logs of their sessions.
Each element is a program name, followed by these properties:

  :home      directory of the program's files
  :variable  environment variable that overrides :home
  :pattern   wildcard pattern for the logs, relative to that directory;
             their names must end in the session ID, a UUID, and \".jsonl\"
  :skip      regexp; leave out logs that match it near the beginning
  :names     regexps for what precedes the name of the session in the log,
             best first; the last match counts
  :index     file with the names of all sessions, in that directory
  :resume    shell command to resume a session, with %s for its ID"
  :group 'lifestream
  :type '(alist :key-type string :value-type plist))

(cl-defstruct (lifestream-agent-session (:copier nil))
  "A session of a coding agent.  START and END are times, as floats."
  program id directory start end log)

(defvar lifestream-agent-logs--cache (make-hash-table :test #'equal)
  "Map from logs to (DIRECTORY . START), or to `skip'.
The beginning of a log does not change.")

(defun lifestream-agent-logs--home (properties)
  "Return the directory of the program with PROPERTIES."
  (let ((variable (plist-get properties :variable)))
    (or (and variable (getenv variable))
        (plist-get properties :home))))

(defun lifestream-agent-logs--files (program)
  "Return the logs of PROGRAM."
  (when-let* ((properties (cdr (assoc program lifestream-agent-logs))))
    (file-expand-wildcards
     (expand-file-name (plist-get properties :pattern)
                       (lifestream-agent-logs--home properties))
     t)))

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
  "Return all sessions of PROGRAM that have a log, in any order.
Leave out those in remote directories."
  (let ((skip (plist-get (cdr (assoc program lifestream-agent-logs)) :skip)))
    (cl-loop
     for log in (lifestream-agent-logs--files program)
     for id = (and (string-match "\\([0-9a-f-]\\{36\\}\\)\\.jsonl\\'" log)
                   (match-string 1 log))
     for head = (and id (with-memoization
                            (gethash log lifestream-agent-logs--cache)
                          (ignore-errors (lifestream-agent-logs--read log skip))))
     ;; Merely looking at a remote directory would connect to it.
     for attributes = (and (consp head)
                           (not (file-remote-p (car head)))
                           (file-attributes log))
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

(defvar lifestream-agent-logs--names (make-hash-table :test #'equal)
  "Map from files to (TIME . VALUE), where TIME is when they were changed.")

(defun lifestream-agent-logs--cached (file function)
  "Return the value of FUNCTION, called with FILE, unless FILE is unchanged.
Then return the last value.  If there is no FILE, return nil."
  (when-let* ((attributes (file-attributes file)))
    (let ((time (file-attribute-modification-time attributes))
          (cached (gethash file lifestream-agent-logs--names)))
      (unless (and cached (time-equal-p time (car cached)))
        (setq cached (cons time (ignore-errors (funcall function file))))
        (puthash file cached lifestream-agent-logs--names))
      (cdr cached))))

(defun lifestream-agent-logs--read-name (log regexps)
  "Return the last string after one of REGEXPS near the end of LOG, or nil.
The first of REGEXPS that is found counts."
  (with-temp-buffer
    (let ((size (file-attribute-size (file-attributes log)))
          (coding-system-for-read 'utf-8-unix)
          (case-fold-search nil))
      (insert-file-contents log nil (max 0 (- size 262144)) size)
      (cl-some (lambda (regexp)
                 (goto-char (point-max))
                 (when (re-search-backward
                        (concat regexp "\\(\"\\(?:[^\"\\\n]\\|\\\\.\\)+\"\\)") nil t)
                   (ignore-errors (json-parse-string (match-string 1)))))
               regexps))))

(defun lifestream-agent-logs--read-index (file)
  "Return a hash table from session IDs to names, read from FILE."
  (let ((names (make-hash-table :test #'equal))
        (coding-system-for-read 'utf-8-unix))
    (with-temp-buffer
      (insert-file-contents file)
      (while (not (eobp))
        (when-let* ((entry (ignore-errors
                             (json-parse-string
                              (buffer-substring (point) (line-end-position)))))
                    (name (gethash "thread_name" entry)))
          ;; A later line is a new name.
          (puthash (gethash "id" entry) name names))
        (forward-line 1)))
    names))

(defun lifestream-agent-logs-name (program id log)
  "Return the name of the session of PROGRAM with ID, or nil.
LOG is its log.  If `lifestream-agent-titles' is nil, return nil."
  (when lifestream-agent-titles
    (let* ((properties (cdr (assoc program lifestream-agent-logs)))
           (regexps (plist-get properties :names))
           (index (plist-get properties :index)))
      (cond
       (regexps
        (lifestream-agent-logs--cached
         log (lambda (log) (lifestream-agent-logs--read-name log regexps))))
       (index
        (when-let* ((names (lifestream-agent-logs--cached
                            (expand-file-name
                             index (lifestream-agent-logs--home properties))
                            #'lifestream-agent-logs--read-index)))
          (gethash id names)))))))

(defun lifestream-agent-logs-find-name (program id)
  "Return the name of the session of PROGRAM with ID, or nil."
  (when-let* ((log (cl-find-if (lambda (log)
                                 (string-suffix-p (concat id ".jsonl") log))
                               (lifestream-agent-logs--files program))))
    (lifestream-agent-logs-name program id log)))

(defun lifestream-agent-logs-directory (program id)
  "Return the directory where the session of PROGRAM with ID was started.
Return nil if this is not known, or if it is gone."
  (when-let* ((session (cl-find id (lifestream-agent-logs-sessions program)
                                :key #'lifestream-agent-session-id
                                :test #'equal))
              (directory (lifestream-agent-session-directory session))
              ((file-directory-p directory)))
    directory))

(defun lifestream-agent-logs-resume-command (program id)
  "Return the shell command to resume the session of PROGRAM with ID, or nil."
  (when-let* ((command (plist-get (cdr (assoc program lifestream-agent-logs))
                                  :resume)))
    (format command (shell-quote-argument id))))

;;;; Searching

(declare-function lifestream-search-grep "lifestream-search"
                  (patterns files &rest options))
(declare-function lifestream-search-exact-p "lifestream-search" (word))
(declare-function lifestream-search-match-p "lifestream-search" (words text))
(declare-function lifestream-search-next-line "lifestream-search" ())

(defconst lifestream-agent-logs--injected
  (rx bos (* space)
      (or "# AGENTS.md"
          (seq "<" (or "system-reminder" "task-notification" "command-"
                       "local-command-" "bash-" "environment_context"
                       "user_instructions" "subagent_notification"
                       "turn_aborted" "recommended_plugins"
                       "codex_internal_context" "skill"))))
  "Regexp for the start of text in user messages that the user did not write.")

(defun lifestream-agent-logs--longest (words)
  "Return the longest of WORDS."
  (car (sort (copy-sequence words)
             (lambda (a b) (> (length a) (length b))))))

(defun lifestream-agent-logs--regexp (word)
  "Return an extended regexp for lines of a log with WORD in a message.
The word must be in a string that is the text of the message: logs are
mostly output of tools, which takes long to read."
  (let ((json (substring (decode-coding-string (json-serialize word) 'utf-8)
                         1 -1)))
    ;; This is how it is written inside of a JSON string.
    (concat "\"role\": ?\"(user|assistant)\""
            "(, ?\"content\": ?\"|.*\"text\": ?\")([^\"\\\\]|\\\\.)*"
            (replace-regexp-in-string "[][\\.*+?(){}|^$]" "\\\\\\&" json))))

(defun lifestream-agent-logs--message (entry)
  "Return (ROLE . TEXT) of the log ENTRY, an alist, or nil.
The programs use about the same format for messages."
  (let-alist entry
    (let* ((message (pcase .type
                      ((or "user" "assistant" "message") .message)
                      ("response_item" .payload)))
           (role (alist-get 'role message))
           (content (alist-get 'content message)))
      (when (and (member role '("user" "assistant"))
                 (not (eq t .isMeta)))
        (let ((texts (cl-remove-if-not
                      #'stringp
                      (if (stringp content) (list content)
                        (mapcar (lambda (part)
                                  (and (member (alist-get 'type part)
                                               '("text" "input_text" "output_text"))
                                       (alist-get 'text part)))
                                content)))))
          (when (equal role "user")
            (setq texts (cl-remove-if
                         (lambda (text)
                           (string-match-p lifestream-agent-logs--injected text))
                         texts)))
          (and texts (cons role (string-join texts "\n"))))))))

(defun lifestream-agent-logs--matches (words)
  "Return the messages with all WORDS in the output in the current buffer.
The value is a hash table from logs to lists of (ROLE . TEXT), last first."
  (let ((matches (make-hash-table :test #'equal)))
    (while-let ((log (lifestream-search-next-line)))
      (when-let* ((message (lifestream-agent-logs--message
                            (ignore-errors
                              (json-parse-buffer :object-type 'alist
                                                 :array-type 'list
                                                 :null-object nil
                                                 :false-object nil))))
                  ((lifestream-search-match-p words (cdr message))))
        (push (cons (if (equal (car message) "user") "you" "agent")
                    (cdr message))
              (gethash log matches))))
    matches))

(defun lifestream-agent-logs-search (words directory describe)
  "Return jobs that search the sessions in DIRECTORY for WORDS.
This is for :search in `lifestream-defprovider'.  DESCRIBE is called with a
session and returns a document.  What tools were called with and what they
printed is not searched, nor is text that the programs add to messages."
  (when-let* ((sessions
               (cl-loop for (program) in lifestream-agent-logs
                        append (lifestream-agent-logs-sessions program)))
              (sessions
               (if directory
                   (cl-remove-if-not
                    (lambda (session)
                      (string-prefix-p
                       directory (lifestream-agent-session-directory session)))
                    sessions)
                 sessions))
              ;; The other words are checked later.
              (word (lifestream-agent-logs--longest words)))
    (list
     (cons (lifestream-search-grep
            (list (lifestream-agent-logs--regexp word))
            (mapcar #'lifestream-agent-session-log sessions)
            'regexp 'text (and (lifestream-search-exact-p word) 'exact))
           (lambda ()
             (let ((matches (lifestream-agent-logs--matches words)))
               (cl-loop for session in sessions
                        for found = (gethash (lifestream-agent-session-log session)
                                             matches)
                        when found
                        collect (cons (funcall describe session) found))))))))

(provide 'lifestream-agent-logs)
;;; lifestream-agent-logs.el ends here
