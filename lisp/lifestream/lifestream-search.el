;;; lifestream-search.el --- Search the sessions of coding agents  -*- lexical-binding: t; -*-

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

;; `lifestream-search-sessions' finds the sessions in which you or the agent
;; said something.  It reads the logs of the agents, see
;; `lifestream-agent-logs', with ripgrep or grep.  Nothing is stored.
;;
;; What tools were called with and what they printed is not searched, nor is
;; text that the programs add to your messages.

;;; Code:

(require 'lifestream-view)
(require 'lifestream-agent-logs)
(require 'lifestream-terminal)

(defcustom lifestream-search-matches 3
  "How many matching messages to show for each session."
  :group 'lifestream
  :type 'natnum)

(defface lifestream-search-match '((t :inherit match))
  "Face for the words that were searched for."
  :group 'lifestream)

(defconst lifestream-search--injected
  (rx bos (* space)
      (or "# AGENTS.md"
          (seq "<" (or "system-reminder" "task-notification" "command-"
                       "local-command-" "bash-" "environment_context"
                       "user_instructions" "subagent_notification"
                       "turn_aborted" "recommended_plugins"
                       "codex_internal_context" "skill"))))
  "Regexp for the start of text in user messages that the user did not write.")

(defvar lifestream-search--history nil)

(defvar-local lifestream-search--query nil "What was searched for.")
(defvar-local lifestream-search--directory nil
  "Search only the sessions in this directory, if non-nil.")
(defvar-local lifestream-search--process nil "The running search, or nil.")

;;;; Reading logs

(defun lifestream-search--words (query)
  "Split QUERY into words; text in double quotes is one word."
  (or (condition-case nil
          (remove "" (split-string-and-unquote query))
        (error (user-error "Missing quotation mark")))
      (user-error "Nothing to search for")))

(defun lifestream-search--regexp (words)
  "Return an extended regexp for lines of a log that may match WORDS.
It looks for the longest word only, in a message of the user or agent."
  (let* ((word (car (sort (copy-sequence words)
                          (lambda (a b) (> (length a) (length b))))))
         ;; As it is written inside of a JSON string.
         (json (substring (decode-coding-string (json-serialize word) 'utf-8)
                          1 -1)))
    (concat "\"role\": ?\"(user|assistant)\".*"
            (replace-regexp-in-string "[][\\.*+?(){}|^$]" "\\\\\\&" json))))

(defun lifestream-search--command (regexp files)
  "Return the command to print the lines of FILES that match REGEXP.
Each line comes after the file name and a null character."
  (append (cond ((executable-find "rg")
                 '("rg" "--no-config" "--no-heading" "--no-line-number"
                   "--color=never" "--with-filename" "--null" "--text"
                   "--ignore-case"))
                ((executable-find "grep")
                 '("grep" "-E" "-i" "-a" "-H" "--null" "--color=never"))
                (t (user-error "This needs ripgrep or grep")))
          (list "-e" regexp "--")
          files))

(defun lifestream-search--message (entry)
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
                           (string-match-p lifestream-search--injected text))
                         texts)))
          (and texts (cons role (string-join texts "\n"))))))))

(defun lifestream-search--parse (words)
  "Return the matches of WORDS in the output in the current buffer.
The value is a hash table from logs to lists of (ROLE . TEXT), last first."
  (let ((matches (make-hash-table :test #'equal))
        (case-fold-search t)
        (regexps (mapcar #'regexp-quote words)))
    (goto-char (point-min))
    (while (not (eobp))
      (let ((end (line-end-position)))
        (when-let* ((null (search-forward "\0" end t))
                    (log (buffer-substring-no-properties
                          (line-beginning-position) (1- null)))
                    (entry (ignore-errors
                             (json-parse-buffer :object-type 'alist
                                                :array-type 'list
                                                :null-object nil
                                                :false-object nil)))
                    (message (lifestream-search--message entry))
                    ((cl-every (lambda (regexp)
                                 (string-match-p regexp (cdr message)))
                               regexps)))
          (push message (gethash log matches)))
        (goto-char end)
        (forward-line 1)))
    matches))

;;;; Showing the results

(defun lifestream-search--snippet (text words)
  "Return the part of TEXT around the first of WORDS, on one line."
  (let* ((case-fold-search t)
         (start (string-match (regexp-quote (car words)) text))
         (from (max 0 (- start 40)))
         (snippet (concat (if (> from 0) "…" "")
                          (string-trim
                           (replace-regexp-in-string
                            "[ \t\n]+" " "
                            ;; Start with a whole word, if there are spaces.
                            (if (and (> from 0)
                                     (string-match "[ \t\n]" text from)
                                     (< (match-end 0) start))
                                (substring text (match-end 0)
                                           (min (length text) (+ start 160)))
                              (substring text from
                                         (min (length text) (+ start 160)))))))))
    (dolist (word words)
      (let ((position 0))
        (while (string-match (regexp-quote word) snippet position)
          (setq position (match-end 0))
          (put-text-property (match-beginning 0) position
                             'face 'lifestream-search-match snippet))))
    (truncate-string-to-width snippet 110 nil nil t)))

(defun lifestream-search--document (session)
  "Return SESSION as a `lifestream-doc'."
  (let* ((provider (lifestream--provider 'terminal))
         (subject (lifestream--subject
                   provider (lifestream-terminal-session-document session)))
         (key (plist-get subject :key)))
    (lifestream--make-doc
     :id (caar (sqlite-select (lifestream--db)
                              "SELECT id FROM documents WHERE key = ?"
                              (list key)))
     :key key
     :kind (plist-get subject :kind)
     :file (plist-get subject :file)
     :title (plist-get subject :title)
     :time (lifestream-agent-session-end session))))

(defun lifestream-search--insert (sessions matches words)
  "Insert those of SESSIONS that have MATCHES of WORDS."
  (let (day (found 0))
    (dolist (session sessions)
      (when-let* ((messages (gethash (lifestream-agent-session-log session)
                                     matches)))
        (let* ((doc (lifestream-search--document session))
               (heading (lifestream--day-heading doc))
               (start (point)))
          (cl-incf found)
          (unless (equal heading day)
            (insert "\n" (propertize heading 'face 'lifestream-day) "\n")
            (setq day heading start (point)))
          (setf (lifestream-doc-count doc) (length messages))
          (lifestream--insert-document doc)
          (dolist (message (take lifestream-search-matches messages))
            (insert "           "
                    (propertize (if (equal (car message) "user") "you    " "agent  ")
                                'face 'lifestream-detail)
                    (lifestream-search--snippet (cdr message) words)
                    "\n"))
          (put-text-property start (point) 'lifestream-document doc))))
    (when (= found 0)
      (insert "\nNothing found.\n"))
    found))

(defun lifestream-search--finish (process sessions words)
  "Show what PROCESS found in SESSIONS for WORDS."
  (let ((output (process-buffer process))
        (buffer (process-get process 'lifestream-buffer)))
    (unwind-protect
        (when (and (buffer-live-p buffer)
                   (eq process (buffer-local-value 'lifestream-search--process
                                                   buffer)))
          (with-current-buffer buffer
            (setq lifestream-search--process nil)
            (let ((inhibit-read-only t)
                  (matches (with-current-buffer output
                             (lifestream-search--parse words))))
              (erase-buffer)
              ;; 1 means that nothing was found.
              (if (and (> (process-exit-status process) 1)
                       (hash-table-empty-p matches))
                  (insert "\nThe search failed: "
                          (with-current-buffer output
                            (string-trim (buffer-string)))
                          "\n")
                (lifestream-search--insert sessions matches words))
              (goto-char (point-min))
              (when-let* ((match (text-property-search-forward
                                  'lifestream-document)))
                (goto-char (prop-match-beginning match))
                (dolist (window (get-buffer-window-list nil nil t))
                  (set-window-point window (point)))))))
      (kill-buffer output))))

(defun lifestream-search--stop ()
  "Stop the search of the current buffer."
  (when (process-live-p lifestream-search--process)
    (delete-process lifestream-search--process))
  (setq lifestream-search--process nil))

(defun lifestream-search--run (&rest _)
  "Search again, for what the current buffer shows."
  (lifestream-search--stop)
  (let* ((words (lifestream-search--words lifestream-search--query))
         (sessions
          (sort (cl-loop
                 for (program) in lifestream-agent-logs
                 append (cl-remove-if-not
                         (lambda (session)
                           (let ((dir (lifestream-agent-session-directory session)))
                             (and (or (not lifestream-search--directory)
                                      (string-prefix-p
                                       lifestream-search--directory dir))
                                  (not (lifestream--excluded-p dir)))))
                         (lifestream-agent-logs-sessions program)))
                (lambda (a b) (> (lifestream-agent-session-end a)
                                 (lifestream-agent-session-end b)))))
         (inhibit-read-only t))
    (erase-buffer)
    (if (null sessions)
        (insert "\nThere are no sessions here.\n")
      (insert "\nSearching " (number-to-string (length sessions)) " sessions…\n")
      (let ((default-directory (expand-file-name "~/"))
            (output (generate-new-buffer " *lifestream search*" t)))
        (setq lifestream-search--process
              (make-process
               :name "lifestream-search"
               :buffer output
               :command (lifestream-search--command
                         (lifestream-search--regexp words)
                         (mapcar #'lifestream-agent-session-log sessions))
               :coding '(utf-8-unix . utf-8-unix)
               :connection-type 'pipe
               :noquery t
               :sentinel (lambda (process _event)
                           (unless (process-live-p process)
                             (lifestream-search--finish process sessions words)))))
        (process-put lifestream-search--process
                     'lifestream-buffer (current-buffer))))))

(defun lifestream-search--move (count)
  "Move to the COUNTth session from here."
  (let ((step (if (< count 0) -1 1)))
    (dotimes (_ (abs count))
      (let ((start (point))
            (doc (get-text-property (point) 'lifestream-document)))
        (beginning-of-line)
        (while (and (zerop (forward-line step))
                    (not (eobp))
                    (or (null (get-text-property (point) 'lifestream-document))
                        (eq doc (get-text-property (point) 'lifestream-document)))
                    (not (and (bobp) (< step 0)))))
        (if (or (null (get-text-property (point) 'lifestream-document))
                (eq doc (get-text-property (point) 'lifestream-document)))
            (progn (goto-char start) (user-error "No more sessions"))
          ;; To its first line.
          (let ((new (get-text-property (point) 'lifestream-document)))
            (while (and (not (bobp))
                        (eq new (get-text-property (1- (point))
                                                   'lifestream-document)))
              (forward-line -1))))))))

(defun lifestream-search-next (count)
  "Move to the next session, or COUNT sessions."
  (interactive "p" lifestream-search-mode)
  (lifestream-search--move count))

(defun lifestream-search-previous (count)
  "Move to the previous session, or COUNT sessions."
  (interactive "p" lifestream-search-mode)
  (lifestream-search--move (- count)))

(defvar-keymap lifestream-search-mode-map
  :parent special-mode-map
  "RET" #'lifestream-open
  "o"   #'lifestream-open-other-window
  "n"   #'lifestream-search-next
  "p"   #'lifestream-search-previous
  "G"   #'lifestream-search-sessions)

(define-derived-mode lifestream-search-mode special-mode "Lifestream-Search"
  "Major mode for sessions found by `lifestream-search-sessions'.

\\{lifestream-search-mode-map}"
  :interactive nil
  (setq truncate-lines t
        header-line-format
        '(:eval (concat " Sessions · "
                        (if lifestream-search--directory
                            (concat (abbreviate-file-name
                                     lifestream-search--directory)
                                    " · ")
                          "")
                        (propertize (string-replace
                                     "%" "%%" (or lifestream-search--query ""))
                                    'face 'lifestream-day))))
  (setq-local revert-buffer-function #'lifestream-search--run)
  (add-hook 'kill-buffer-hook #'lifestream-search--stop nil t))

;;;###autoload
(defun lifestream-search-sessions (query &optional directory)
  "Find the sessions of coding agents in which QUERY was said.
QUERY is words that must all be in the same message, by you or the agent,
in any order; put several in double quotes to find them together.  Case
does not matter.

DIRECTORY, if non-nil, limits the search to sessions there.  In a stream
of a project, this is the project; with a prefix argument, search all."
  (interactive
   (let ((directory (and (not current-prefix-arg)
                         (cond ((derived-mode-p 'lifestream-view-mode)
                                lifestream--directory)
                               ((derived-mode-p 'lifestream-search-mode)
                                lifestream-search--directory)))))
     (list (read-string (if directory
                            (format "Search sessions in %s: "
                                    (abbreviate-file-name directory))
                          "Search sessions: ")
                        nil 'lifestream-search--history)
           directory)))
  (lifestream-search--words query)      ; Signal errors now.
  (pop-to-buffer-same-window (get-buffer-create "*lifestream: search*"))
  (unless (derived-mode-p 'lifestream-search-mode)
    (lifestream-search-mode))
  (setq lifestream-search--query query
        lifestream-search--directory directory)
  (lifestream-search--run))

(provide 'lifestream-search)
;;; lifestream-search.el ends here
