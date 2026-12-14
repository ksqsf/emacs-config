;;; lifestream-search.el --- Search in the contents of documents  -*- lexical-binding: t; -*-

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

;; `lifestream-search' finds the documents of your stream that contain some
;; words: files you have used, commits by their messages, and what was said
;; in the sessions of coding agents, and mail with mu4e or notmuch.  All other
;; documents are found by their titles.  Nothing is stored.
;;
;; Files are searched here, with ripgrep or grep.  Providers do the rest, see
;; :search in `lifestream-defprovider'.

;;; Code:

(require 'lifestream-view)
(require 'text-property-search)

(defcustom lifestream-search-matches 3
  "How many matches to show for each document."
  :group 'lifestream
  :type 'natnum)

(defcustom lifestream-search-max-file-size (* 5 1024 1024)
  "Do not search in files with more bytes than this."
  :group 'lifestream
  :type 'natnum)

(defface lifestream-search-match '((t :inherit match))
  "Face for the words that were searched for."
  :group 'lifestream)

(defvar lifestream-search--history nil)

(defvar-local lifestream-search--query nil "What was searched for.")
(defvar-local lifestream-search--processes nil "The running processes.")
(defvar-local lifestream-search--found nil
  "Hash table from keys to (DOC . MATCHES).")
(defvar-local lifestream-search--errors nil "Messages of failed programs.")
(defvar-local lifestream-search--excluded nil
  "Function that tells if a file is excluded.")
(defvar-local lifestream-search--timer nil
  "Timer to show what was found so far.")

;;;; Queries

(defun lifestream-search--parse-query (query)
  "Return (WORDS . FILTER) for QUERY.
FILTER are the terms that are not just text; see `lifestream-filter'."
  (let (words filter)
    (pcase-dolist (`(,negated ,key ,value ,string)
                   (lifestream--filter-terms query))
      (if (or negated key) (push string filter) (push value words)))
    (unless words (user-error "Give some words to search for"))
    (cons (nreverse words) (string-join (nreverse filter) " "))))

(defun lifestream-search--predicate (filter)
  "Return a function that tells if a document matches FILTER and the stream."
  (let ((new (car (lifestream--parse-filter filter)))
        (stream (car (lifestream--parse-filter lifestream--filter))))
    (lambda (doc) (and (funcall new doc) (funcall stream doc)))))

;;;; Matching

(defun lifestream-search-exact-p (word)
  "Return non-nil if the case of WORD matters, as it has capital letters."
  (let ((case-fold-search nil))
    (string-match-p "[[:upper:]]" word)))

(defun lifestream-search-find (word text &optional start)
  "Return the position of WORD in TEXT from START, or nil.
This sets the match data.  Case matters only if WORD has capital letters."
  (let ((case-fold-search (not (lifestream-search-exact-p word))))
    (string-match (regexp-quote word) text start)))

(defun lifestream-search-match-p (words text)
  "Return non-nil if all WORDS are in TEXT."
  (save-match-data
    (cl-every (lambda (word) (lifestream-search-find word text)) words)))

;;;; Programs

(defun lifestream-search-grep (patterns files &rest options)
  "Return a command to print the lines of FILES that match one of PATTERNS.
Before each line is the file name and a null character; read them with
`lifestream-search-next-line'.  OPTIONS can be:

  `exact'   case matters
  `regexp'  PATTERNS are extended regexps, not plain text
  `lines'   print line numbers and a colon before lines, and cut long ones
  `text'    search in files that look like binary ones, too"
  (let ((regexp (memq 'regexp options))
        (lines (memq 'lines options))
        (exact (memq 'exact options))
        (text (memq 'text options)))
    (append
     (cond ((executable-find "rg")
            `("rg" "--no-config" "--no-heading" "--color=never"
              "--with-filename" "--null"
              ,(if exact "--case-sensitive" "--ignore-case")
              ,@(unless regexp '("--fixed-strings"))
              ,@(if lines '("--line-number" "--max-columns=2000"
                            "--max-columns-preview")
                  '("--no-line-number"))
              ,@(and text '("--text"))))
           ((executable-find "grep")
            `("grep" "-H" "--null" "--color=never"
              ,@(unless exact '("-i"))
              ,(if regexp "-E" "-F")
              ,@(and lines '("-n"))
              ,(if text "-a" "-I")))
           (t (user-error "This needs ripgrep or grep")))
     (mapcan (lambda (pattern) (list "-e" pattern)) patterns)
     (list "--")
     files)))

(defun lifestream-search-next-line ()
  "Move to the next line printed by the command of `lifestream-search-grep'.
Return the file name, and leave point after it; return nil at the end.
Call this first at the beginning of the buffer."
  (unless (bobp) (forward-line 1))
  (let (file)
    (while (and (not file) (not (eobp)))
      (let ((start (point)))
        (if (search-forward "\0" (line-end-position) t)
            (setq file (buffer-substring-no-properties start (1- (point))))
          (forward-line 1))))
    file))

;;;; Files

(defun lifestream-search--file-p (doc)
  "Return non-nil if DOC is a file that can be searched."
  (let ((file (lifestream-doc-file doc))
        (key (lifestream-doc-key doc)))
    (and (or (equal key file)
             (when-let* ((provider (car (lifestream--parse-key key))))
               (lifestream-provider-locate provider)))
         (not (file-remote-p file))
         (file-regular-p file)
         (file-readable-p file)
         (<= (file-attribute-size (file-attributes file))
             lifestream-search-max-file-size))))

(defun lifestream-search--files (docs words)
  "Return jobs that search those of DOCS that are files for WORDS.
All of WORDS must be in the file, but not in the same line."
  (when-let* ((docs (cl-remove-if-not #'lifestream-search--file-p docs)))
    (list (cons (lifestream-search-grep
                 words (mapcar #'lifestream-doc-file docs) 'lines
                 (and (cl-every #'lifestream-search-exact-p words) 'exact))
                (lambda () (lifestream-search--found-files docs words))))))

(defun lifestream-search--found-files (docs words)
  "Return those of DOCS with all WORDS in the output in the current buffer."
  (let ((lines (make-hash-table :test #'equal)))
    (while-let ((file (lifestream-search-next-line)))
      (when (looking-at "\\([0-9]+\\):\\(.*\\)")
        (let* ((number (match-string-no-properties 1))
               (text (match-string-no-properties 2))
               (here (cl-remove-if-not (lambda (word)
                                         (lifestream-search-find word text))
                                       words)))
          (when here
            (push (list here number text) (gethash file lines))))))
    (cl-loop
     for doc in docs
     ;; A copy, as several documents can have the same file.
     for found = (reverse (gethash (lifestream-doc-file doc) lines))
     when (and found
               (cl-every (lambda (word)
                           (cl-some (lambda (line) (member word (car line)))
                                    found))
                         words))
     collect (cons doc
                   ;; Best lines first; the sort is stable.
                   (mapcar (pcase-lambda (`(,_ ,number ,text))
                             (cons number text))
                           (sort found (lambda (a b)
                                         (> (length (car a))
                                            (length (car b))))))))))

;;;; Results

(defun lifestream-search--key (doc)
  "Return a string that identifies DOC.
It is the same for the same mail in different programs."
  (let* ((key (lifestream-doc-key doc))
         (parsed (lifestream--parse-key key)))
    (cond ((and parsed (equal (lifestream-doc-kind doc) "mail"))
           (concat "mail:" (string-trim (cdr parsed) "<" ">")))
          ((consp key)
           (format "%s:%s" (lifestream-provider-name (car key)) (cdr key)))
          (t key))))

(defun lifestream-search--add (doc matches)
  "Add DOC with MATCHES to what was found."
  (let* ((key (lifestream-search--key doc))
         (old (gethash key lifestream-search--found)))
    (puthash key (cons (or (car old) doc) (append (cdr old) matches))
             lifestream-search--found)))

(defun lifestream-search--snippet (text words)
  "Return the part of TEXT around the first of WORDS, on one line."
  (let* ((start (apply #'min (or (delq nil (mapcar (lambda (word)
                                                     (lifestream-search-find word text))
                                                   words))
                                 '(0))))
         (end (min (length text) (+ start 160)))
         (from (max 0 (- start 40))))
    ;; Start with a whole word, if there are spaces.
    (when (and (> from 0)
               (string-match "[ \t\n]" text from)
               (< (match-end 0) start))
      (setq from (match-end 0)))
    (let ((snippet (concat (if (> from 0) "…" "")
                           (string-trim (replace-regexp-in-string
                                         "[ \t\n\r]+" " "
                                         (substring text from end))))))
      (dolist (word words)
        (let ((position 0))
          (while (lifestream-search-find word snippet position)
            (setq position (match-end 0))
            (put-text-property (match-beginning 0) position
                               'face 'lifestream-search-match snippet))))
      (truncate-string-to-width snippet 110 nil nil t))))

(defun lifestream-search--insert (words)
  "Insert what was found for WORDS, latest first."
  (let* ((all (sort (hash-table-values lifestream-search--found)
                    (lambda (a b) (> (lifestream-doc-time (car a))
                                     (lifestream-doc-time (car b))))))
         (more (- (length all) lifestream-page-size))
         day)
    (pcase-dolist (`(,found . ,matches) (take lifestream-page-size all))
      (let* ((doc (lifestream--copy-doc found))
             (heading (lifestream--day-heading doc))
             start)
        (unless (equal heading day)
          (insert "\n" (propertize heading 'face 'lifestream-day) "\n")
          (setq day heading))
        (setq start (point))
        (setf (lifestream-doc-count doc) (max 1 (length matches)))
        (lifestream--insert-document doc)
        (pcase-dolist (`(,label . ,text) (take lifestream-search-matches matches))
          (let ((line (point)))
            (insert "         " (propertize (string-pad label 5 nil t)
                                            'face 'lifestream-detail)
                    "  " (lifestream-search--snippet text words) "\n")
            (when (string-match-p "\\`[0-9]+\\'" label)
              (put-text-property line (point) 'lifestream-search-line
                                 (string-to-number label)))))
        (put-text-property start (point) 'lifestream-document doc)))
    (cond (lifestream-search--processes
           (insert "\nSearching…\n"))
          ((null all)
           (insert "\nNothing found.\n")))
    (when (> more 0)
      (insert (format "\n%d older documents are not shown; search for more words.\n"
                      more)))
    (dolist (message lifestream-search--errors)
      (insert "\n" (propertize message 'face 'warning) "\n"))))

(defun lifestream-search--first ()
  "Return the position of the first document, or nil."
  (save-excursion
    (goto-char (point-min))
    (when-let* ((match (text-property-search-forward 'lifestream-document)))
      (prop-match-beginning match))))

(defun lifestream-search--position (key)
  "Return the position of the document with KEY, or nil."
  (save-excursion
    (goto-char (point-min))
    (cl-loop for match = (text-property-search-forward 'lifestream-document)
             while match
             when (equal key (lifestream-search--key (prop-match-value match)))
             return (prop-match-beginning match))))

(defun lifestream-search--show (words)
  "Show what was found for WORDS so far.
Move to the first document, unless the user moved to another one."
  (when (timerp lifestream-search--timer)
    (cancel-timer lifestream-search--timer)
    (setq lifestream-search--timer nil))
  (let* ((inhibit-read-only t)
         (window (get-buffer-window nil t))
         (old (if window (window-point window) (point)))
         (doc (get-text-property old 'lifestream-document))
         (moved (and doc (not (eq old (lifestream-search--first)))
                     (lifestream-search--key doc))))
    (erase-buffer)
    (lifestream-search--insert words)
    (goto-char (or (and moved (lifestream-search--position moved))
                   (lifestream-search--first)
                   (point-min)))
    (dolist (window (get-buffer-window-list nil nil t))
      (set-window-point window (point)))))

(defun lifestream-search--show-soon (words)
  "Show what was found for WORDS so far, in a moment."
  (unless lifestream-search--timer
    (let ((buffer (current-buffer)))
      (setq lifestream-search--timer
            (run-with-timer
             0.05 nil
             (lambda ()
               (when (buffer-live-p buffer)
                 (with-current-buffer buffer
                   (setq lifestream-search--timer nil)
                   (lifestream-search--show words)))))))))

;;;; Searching

(defun lifestream-search--stop ()
  "Stop the search of the current buffer."
  (when (timerp lifestream-search--timer)
    (cancel-timer lifestream-search--timer)
    (setq lifestream-search--timer nil))
  (let ((processes lifestream-search--processes))
    (setq lifestream-search--processes nil)
    (mapc #'delete-process processes)))

(defun lifestream-search--jobs (docs words)
  "Return elements (COMMAND PARSE PROVIDER) to search for WORDS.
DOCS are all documents of the stream; PROVIDER is nil for files."
  (append
   (mapcar (lambda (job) (list (car job) (cdr job) nil))
           (lifestream-search--files docs words))
   (cl-loop
    for provider in lifestream--providers
    for function = (lifestream-provider-search provider)
    when (and function (lifestream--provider-enabled-p provider))
    append (condition-case err
               (mapcar (lambda (job) (list (car job) (cdr job) provider))
                       (funcall function words lifestream--directory))
             (error (push (format "%s: %s" (lifestream-provider-name provider)
                                  (error-message-string err))
                          lifestream-search--errors)
                    nil)))))

(defun lifestream-search--start (job words predicate)
  "Start JOB, one of those that `lifestream-search--jobs' returned.
WORDS and PREDICATE are for `lifestream-search--finish'."
  (let* ((default-directory (expand-file-name "~/"))
         (buffer (current-buffer))
         ;; There can be many megabytes.
         (read-process-output-max (max read-process-output-max (* 1024 1024)))
         (process-adaptive-read-buffering nil)
         ;; Warnings must not end up among the results.
         (errors (make-pipe-process
                  :name "lifestream-search-errors"
                  :buffer (generate-new-buffer " *lifestream search errors*" t)
                  :coding 'utf-8-unix
                  :noquery t
                  :sentinel #'ignore))
         (process
          (make-process
           :name "lifestream-search"
           :buffer (generate-new-buffer " *lifestream search*" t)
           :stderr errors
           :command (car job)
           :coding '(utf-8-unix . utf-8-unix)
           :connection-type 'pipe
           :noquery t
           :sentinel (lambda (process _event)
                       (unless (process-live-p process)
                         (lifestream-search--finish
                          process buffer job words predicate))))))
    (process-put process 'lifestream-errors errors)
    (push process lifestream-search--processes)))

(defun lifestream-search--read-errors (errors)
  "Return the messages that the process ERRORS gets."
  (while (accept-process-output errors 0.05))
  (with-current-buffer (process-buffer errors)
    (truncate-string-to-width (string-trim (buffer-string)) 200)))

(defun lifestream-search--finish (process buffer job words predicate)
  "Add what PROCESS found to BUFFER, and show all if it was the last one.
JOB is what it ran; only documents that match PREDICATE are added.  WORDS
were searched for."
  (let ((output (process-buffer process))
        (errors (process-get process 'lifestream-errors)))
    (unwind-protect
        (when (and (buffer-live-p buffer)
                   (memq process (buffer-local-value
                                  'lifestream-search--processes buffer)))
          (with-current-buffer buffer
            (pcase-let ((`(,command ,parse ,provider) job))
              (condition-case err
                  (let ((found (with-current-buffer output
                                 (goto-char (point-min))
                                 (funcall parse)))
                        (failed (> (process-exit-status process) 1)))
                    (when (eq found t)
                      (setq found nil failed nil))
                    ;; 1 means that nothing was found.
                    (when (and (null found) failed)
                      (error "%s" (lifestream-search--read-errors errors)))
                    (pcase-dolist (`(,document . ,matches) found)
                      (let ((doc (if provider
                                     (lifestream--live-doc provider document)
                                   document)))
                        (when (and (funcall predicate doc)
                                   (not (funcall lifestream-search--excluded
                                                 (lifestream-doc-file doc))))
                          (lifestream-search--add doc matches)))))
                (error (push (format "%s: %s" (car command)
                                     (error-message-string err))
                             lifestream-search--errors))))
            (setq lifestream-search--processes
                  (delq process lifestream-search--processes))
            (if lifestream-search--processes
                (lifestream-search--show-soon words)
              (lifestream-search--show words))))
      (let ((buffer (process-buffer errors)))
        (delete-process errors)
        (kill-buffer buffer))
      (kill-buffer output))))

(defun lifestream-search--run (&rest _)
  "Search again, for what the current buffer shows."
  (lifestream-search--stop)
  (lifestream--flush-quietly)
  (pcase-let* ((`(,words . ,filter)
                (lifestream-search--parse-query lifestream-search--query))
               (predicate (lifestream-search--predicate filter))
               (inhibit-read-only t))
    (setq lifestream-search--found (make-hash-table :test #'equal)
          lifestream-search--errors nil
          lifestream-search--excluded (lifestream--exclusion-test))
    (erase-buffer)
    (insert "\nSearching…\n")
    (let ((docs (cl-remove-if-not
                 predicate
                 (lifestream--candidates
                  ;; With until:, documents count as they were then.
                  (let ((lifestream--filter (concat lifestream--filter " " filter)))
                    (lifestream--until))
                  nil))))
      (dolist (doc docs)
        (when (lifestream-search-match-p words (lifestream-doc-title doc))
          (lifestream-search--add doc nil)))
      (dolist (job (lifestream-search--jobs docs words))
        (lifestream-search--start job words predicate)))
    (if lifestream-search--processes
        (lifestream-search--show-soon words)
      (lifestream-search--show words))))

;;;; Commands

(defun lifestream-search--open (display)
  "Open the document at point with DISPLAY, at the line that was found."
  (let ((line (get-text-property (point) 'lifestream-search-line)))
    (lifestream--open (lifestream--document-at-point) display)
    (when (and line buffer-file-name)
      (widen)
      (goto-char (point-min))
      (forward-line (1- line)))))

(defun lifestream-search-open ()
  "Open the document at point, at the line that was found."
  (interactive nil lifestream-search-mode)
  (lifestream-search--open #'pop-to-buffer-same-window))

(defun lifestream-search-open-other-window ()
  "Open the document at point in another window, at the line found."
  (interactive nil lifestream-search-mode)
  (lifestream-search--open #'switch-to-buffer-other-window))

(defun lifestream-search--move (count)
  "Move to the COUNTth document from here."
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
            (progn (goto-char start) (user-error "No more documents"))
          ;; To its first line.
          (let ((new (get-text-property (point) 'lifestream-document)))
            (while (and (not (bobp))
                        (eq new (get-text-property (1- (point))
                                                   'lifestream-document)))
              (forward-line -1))))))))

(defun lifestream-search-next (count)
  "Move to the next document, or COUNT documents."
  (interactive "p" lifestream-search-mode)
  (lifestream-search--move count))

(defun lifestream-search-previous (count)
  "Move to the previous document, or COUNT documents."
  (interactive "p" lifestream-search-mode)
  (lifestream-search--move (- count)))

(defvar-keymap lifestream-search-mode-map
  :parent special-mode-map
  "RET" #'lifestream-search-open
  "o"   #'lifestream-search-open-other-window
  "n"   #'lifestream-search-next
  "p"   #'lifestream-search-previous
  "G"   #'lifestream-search)

(define-derived-mode lifestream-search-mode special-mode "Lifestream-Search"
  "Major mode for documents found by `lifestream-search'.

\\{lifestream-search-mode-map}"
  :interactive nil
  (setq truncate-lines t
        lifestream--visits t
        header-line-format '(:eval (lifestream-search--header-line)))
  (setq-local revert-buffer-function #'lifestream-search--run)
  (add-hook 'kill-buffer-hook #'lifestream-search--stop nil t))

(defun lifestream-search--header-line ()
  "Return the header line."
  (concat " Search · "
          (string-replace
           "%" "%%"
           (concat (if lifestream--directory
                       (concat (abbreviate-file-name lifestream--directory) " · ")
                     "")
                   (if (string-blank-p lifestream--filter) ""
                     (concat lifestream--filter " · "))
                   (propertize (or lifestream-search--query "")
                               'face 'lifestream-day)))))

;;;###autoload
(defun lifestream-search (query &optional directory filter)
  "Find the documents of your stream that contain the words in QUERY.
This searches in files that you have used, in the messages of commits, in
what was said in sessions of coding agents, in all mail that mu or
notmuch know, and in the titles of all documents.  All words must be in
the document, for agents in the same message.  Double quotes keep words
together.  Case matters only for words with capital letters, and never in
the text of mail.

QUERY can also have the terms of `lifestream-filter' that are not just
text, for example \"sqlite kind:commit,agent since:1m\".

DIRECTORY and FILTER limit the search, if non-nil.  In a stream they are
those of the stream; with a prefix argument, search everything."
  (interactive
   (let* ((here (and (not current-prefix-arg)
                     (derived-mode-p 'lifestream-view-mode
                                     'lifestream-search-mode)))
          (directory (and here lifestream--directory))
          (filter (and here (not (string-blank-p lifestream--filter))
                       lifestream--filter))
          (place (string-join
                  (delq nil (list (and directory (abbreviate-file-name directory))
                                  filter))
                  ", ")))
     (list (read-string (if (string-empty-p place) "Search: "
                          (format "Search in %s: " place))
                        nil 'lifestream-search--history)
           directory filter)))
  ;; Signal errors now.
  (lifestream--parse-filter (cdr (lifestream-search--parse-query query)))
  (pop-to-buffer-same-window (get-buffer-create "*lifestream: search*"))
  (unless (derived-mode-p 'lifestream-search-mode)
    (lifestream-search-mode))
  (setq lifestream-search--query query
        lifestream--directory directory
        lifestream--filter (or filter ""))
  (lifestream-search--run))

(provide 'lifestream-search)
;;; lifestream-search.el ends here
