;;; lifestream-view.el --- Look at your stream  -*- lexical-binding: t; -*-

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

;; The viewer of Lifestream, opened with `lifestream'.  It shows what
;; lifestream.el recorded and what providers list, with filters, saved
;; streams, the history of a document, and reminders.

;;; Code:

;; lifestream.el loads this file, so do not load that one from here, except
;; to compile: its macros and structures must be known then.
(eval-when-compile
  (when (bound-and-true-p byte-compile-current-file)
    (require 'lifestream)))

;;;; Viewer

(defvar-local lifestream--as-of nil
  "Show the stream as it was at this time, or now if nil.")
(defvar-local lifestream--limit nil
  "Maximum number of documents to show.")
(defvar-local lifestream--visits nil
  "Buffer-local value of `lifestream-show-visits'.")

(defvar-local lifestream--directory nil
  "If non-nil, show only documents in this directory.")

(defvar-local lifestream--around nil
  "If non-nil, show only activity in this interval, a cons (START . END).")

(defun lifestream--select (as-of limit visits &optional directory since)
  "Return at most LIMIT documents as of time AS-OF, latest first.
If VISITS is nil, ignore visits.  If DIRECTORY is non-nil, return only
documents in it; it must be absolute and end in a slash.  If SINCE is
non-nil, ignore activity before that time.

They are of type `lifestream-doc'."
  (sqlite-select
   (lifestream--db)
   (format
    "WITH latest AS (
       SELECT document, MAX(time) AS time FROM events
       WHERE time <= ? AND time >= ? %s %s
       GROUP BY document ORDER BY 2 DESC LIMIT ?)
     SELECT d.id, d.key, d.kind, d.file, d.title, l.time,
            (SELECT COUNT(*) FROM events e
             WHERE e.document = l.document AND e.action <> 'visit'
               AND e.time <= l.time AND e.time >= ?
               AND e.time >= CAST(strftime('%%s',
                     date(l.time, 'unixepoch', 'localtime'), 'utc') AS REAL))
     FROM latest l JOIN documents d ON d.id = l.document
     ORDER BY l.time DESC"
    (if visits "" "AND action <> 'visit'")
    (if directory
        "AND document IN (SELECT id FROM documents
                          WHERE substr(file, 1, length(?)) = ?)"
      ""))
   `(,as-of ,(or since 0) ,@(and directory (list directory directory)) ,limit
            ,(or since 0))))

(defvar-local lifestream--future-days nil
  "Buffer-local value of `lifestream-future-days'.")
(defvar-local lifestream--future-cache nil
  "Cons of the time when the future was computed, and the documents.")

(defconst lifestream--future-cache-seconds 300
  "Seconds after which the future is computed again.")

(defvar-local lifestream--filter ""
  "Filter of the stream; see `lifestream-filter'.")

(defun lifestream--live-doc (provider document)
  "Return DOCUMENT, a plist that PROVIDER listed, as a `lifestream-doc'."
  (let ((subject (lifestream--subject provider document)))
    (lifestream--make-doc
     :key (if (plist-get document :recorded)
              (plist-get subject :key)
            (cons provider (plist-get document :id)))
     :kind (plist-get subject :kind)
     :file (plist-get subject :file)
     :title (plist-get subject :title)
     :time (plist-get document :time)
     :all-day (plist-get document :all-day)
     :overdue (plist-get document :overdue))))

(defun lifestream--list-live (accessor &rest args)
  "Return the documents that providers list when called with ARGS.
ACCESSOR returns the function of a provider to call."
  (cl-loop
   for provider in lifestream--providers
   for function = (funcall accessor provider)
   when (and function (lifestream--provider-enabled-p provider))
   append (condition-case err
              (mapcar (lambda (document)
                        (lifestream--live-doc provider document))
                      (apply function args))
            (error (message "Lifestream: %s: %s"
                            (lifestream-provider-name provider)
                            (error-message-string err))
                   nil))))

(defun lifestream--reminders (start end)
  "Return the documents with a reminder between START and END."
  (sqlite-select
   (lifestream--db)
   "SELECT d.id, d.key, d.kind, d.file, d.title, e.time, 1
    FROM events e JOIN documents d ON d.id = e.document
    WHERE e.action = 'reminder' AND e.time > ? AND e.time <= ?"
   (list start end)))

(defconst lifestream--filter-keys '("kind" "in" "since" "until" "on")
  "Words that have a meaning before a colon in a filter.")

(defun lifestream--filter-terms (filter)
  "Split the string FILTER into terms.
Each term is a list (NEGATED KEY VALUE STRING), where KEY is nil for plain
text, and STRING is the term as it was written."
  (let ((start 0) terms)
    (while (string-match
            (rx (group (? "-"))
                (? (group (+ (any "a-z"))) ":")
                (or (seq "\"" (group (* (not "\""))) (? "\""))
                    (group (+ (not (any " \t\n\""))))))
            filter start)
      (let* ((string (match-string 0 filter))
             (negated (equal (match-string 1 filter) "-"))
             (key (match-string 2 filter))
             (value (or (match-string 3 filter) (match-string 4 filter))))
        (setq start (match-end 0))
        ;; Other words before a colon are text, e.g. in an address.
        (unless (or (null key) (member key lifestream--filter-keys))
          (setq value (concat key ":" value)
                key nil))
        (unless (string-empty-p value)
          (push (list negated key value string) terms))))
    (nreverse terms)))

(defun lifestream--parse-date (string)
  "Return (START . END) of the day or month that STRING means.
Signal a `user-error' if it means none."
  (cond
   ((equal string "today") (lifestream--day-range 0))
   ((equal string "yesterday") (lifestream--day-range -1))
   ((equal string "tomorrow") (lifestream--day-range 1))
   ((string-match "\\`\\([0-9]+\\)\\([dwmy]\\)\\'" string)
    (lifestream--day-range
     (- (* (string-to-number (match-string 1 string))
           (pcase (match-string 2 string) ("d" 1) ("w" 7) ("m" 30) ("y" 365))))))
   ((string-match
     "\\`\\([0-9]\\{4\\}\\)-\\([0-9]\\{2\\}\\)\\(?:-\\([0-9]\\{2\\}\\)\\)?\\'" string)
    (let* ((year (string-to-number (match-string 1 string)))
           (month (string-to-number (match-string 2 string)))
           (day (and (match-string 3 string)
                     (string-to-number (match-string 3 string))))
           (time (lambda (month day)
                   (float-time (encode-time (list 0 0 0 day month year nil -1 nil))))))
      (if day
          (cons (funcall time month day) (- (funcall time month (1+ day)) 0.001))
        (cons (funcall time month 1) (- (funcall time (1+ month) 1) 0.001)))))
   (t (user-error "Not a date: %s" string))))

(defun lifestream--day-range (days)
  "Return (START . END) of the day that is DAYS after today."
  (cons (lifestream--day-start days) (- (lifestream--day-start (1+ days)) 0.001)))

(defun lifestream--term-predicate (key value)
  "Return a function that tells if a document matches VALUE for KEY."
  (let ((text (downcase value)))
    (pcase key
      ("kind" (let ((kinds (split-string text "," t)))
                (lambda (doc) (member (lifestream-doc-kind doc) kinds))))
      ("in" (lambda (doc) (string-search text (lifestream--place-text doc))))
      ("since" (let ((time (car (lifestream--parse-date text))))
                 (lambda (doc) (>= (lifestream-doc-time doc) time))))
      ("until" (let ((time (cdr (lifestream--parse-date text))))
                 (lambda (doc) (<= (lifestream-doc-time doc) time))))
      ("on" (pcase-let ((`(,start . ,end) (lifestream--parse-date text)))
              (lambda (doc) (<= start (lifestream-doc-time doc) end))))
      (_ (lambda (doc)
           (or (string-search text (downcase (lifestream-doc-title doc)))
               (string-search text (lifestream--place-text doc))
               (string-search text (lifestream-doc-kind doc))))))))

(defun lifestream--place-text (doc)
  "Return the text to search for the place of DOC."
  (let ((file (lifestream-doc-file doc)))
    (downcase (if (file-name-absolute-p file)
                  (concat file "\n" (abbreviate-file-name file))
                file))))

(defun lifestream--parse-filter (filter)
  "Return (PREDICATE UNTIL SINCE) for the string FILTER.
PREDICATE tells if a document matches.  UNTIL is the last time that the
filter lets through, or nil: each document is to be shown at its latest
activity before that, not left out because of a later one.  SINCE is the
first time, or nil."
  (let (predicates until since)
    (pcase-dolist (`(,negated ,key ,value ,_) (lifestream--filter-terms filter))
      (let ((predicate (lifestream--term-predicate key value)))
        (when (and (not negated) (member key '("until" "on")))
          (let ((end (cdr (lifestream--parse-date (downcase value)))))
            (setq until (if until (min until end) end))))
        (when (and (not negated) (member key '("since" "on")))
          (let ((start (car (lifestream--parse-date (downcase value)))))
            (setq since (if since (max since start) start))))
        (push (if negated (lambda (doc) (not (funcall predicate doc))) predicate)
              predicates)))
    (list (lambda (doc)
            (cl-every (lambda (predicate) (funcall predicate doc)) predicates))
          until since)))

(defun lifestream--until ()
  "Return the time to show the stream as of, or nil for the present."
  (let ((times (delq nil (list (nth 1 (lifestream--parse-filter lifestream--filter))
                               lifestream--as-of
                               (cdr lifestream--around)))))
    (and times
         (let ((time (apply #'min times)))
           ;; The end of today is still the present.
           (and (or lifestream--as-of lifestream--around (< time (float-time)))
                time)))))

(defconst lifestream--live-limit 5000
  "Number of documents to ask providers for when there is a filter.")

(defvar lifestream--candidates nil
  "If a hash table, it caches the documents to filter.")

(defun lifestream--candidates (as-of limit)
  "Return documents as of time AS-OF or now if nil, latest first.
If LIMIT is nil, return all."
  (let* ((now (float-time))
         ;; Reminders are stored with a time in the future.
         (time (if as-of (min as-of now) now))
         (stored (lifestream--select time (or limit -1) lifestream--visits
                                     lifestream--directory
                                     (car lifestream--around)))
         (live (lifestream--list-live #'lifestream-provider-past
                                      time (or limit lifestream--live-limit)
                                      lifestream--directory)))
    (setq live
          (let ((excluded (lifestream--exclusion-test)))
            (cl-remove-if
             (lambda (doc)
               (or (and lifestream--around
                        (< (lifestream-doc-time doc) (car lifestream--around)))
                   (funcall excluded (lifestream-doc-file doc))))
             live)))
    (if live
        (sort (lifestream--merge live stored)
              (lambda (a b) (> (lifestream-doc-time a) (lifestream-doc-time b))))
      stored)))

(defun lifestream--merge (live stored)
  "Return the documents in LIVE and STORED, each of them once.
A document in both is shown at its latest activity, with the title from
LIVE."
  (let ((by-id (make-hash-table)) (seen (make-hash-table)) merged)
    (dolist (doc stored) (puthash (lifestream-doc-id doc) doc by-id))
    (dolist (doc live)
      (let* ((key (lifestream-doc-key doc))
             (id (and (stringp key)
                      (caar (sqlite-select
                             (lifestream--db)
                             "SELECT id FROM documents WHERE key = ?"
                             (list key)))))
             (other (and id (gethash id by-id)))
             (new (lifestream--copy-doc doc)))
        (when id
          (puthash id t seen)
          (setf (lifestream-doc-id new) id))
        (when other
          (let ((time (lifestream-doc-time doc))
                (other-time (lifestream-doc-time other)))
            ;; The count is that of the day.
            (when (= (time-to-days time) (time-to-days other-time))
              (setf (lifestream-doc-count new)
                    (max 1 (lifestream-doc-count other))))
            (when (>= other-time time)
              (setq new (lifestream--copy-doc other))
              (setf (lifestream-doc-title new) (lifestream-doc-title doc)))))
        (push new merged)))
    (nconc merged
           (cl-remove-if (lambda (doc) (gethash (lifestream-doc-id doc) seen))
                         stored))))

(defun lifestream--past ()
  "Return the past documents to show, latest first.
Return one more than `lifestream--limit' if there are more."
  (let ((limit (1+ lifestream--limit))
        (until (lifestream--until)))
    (if (string-blank-p lifestream--filter)
        (take limit (lifestream--candidates until limit))
      (let ((predicate (car (lifestream--parse-filter lifestream--filter)))
            (docs (if lifestream--candidates
                      (with-memoization (gethash until lifestream--candidates)
                        (lifestream--candidates until nil))
                    (lifestream--candidates until nil))))
        (cl-loop with count = 0
                 for doc in docs
                 while (< count limit)
                 when (funcall predicate doc)
                 collect doc and do (cl-incf count))))))

(defun lifestream--future ()
  "Return the future documents to show, latest first, then overdue ones."
  (when (and lifestream--future-days (not (lifestream--until)))
    (let ((now (float-time))
          (today (lifestream--day-start 0))
          (predicate (car (lifestream--parse-filter lifestream--filter))))
      (unless (and lifestream--future-cache
                   (< (- now (car lifestream--future-cache))
                      lifestream--future-cache-seconds)
                   (>= (car lifestream--future-cache) today))
        (setq lifestream--future-cache
              (cons now (lifestream--list-live
                         #'lifestream-provider-future
                         now
                         (lifestream--day-start (1+ lifestream--future-days))))))
      (sort (cl-remove-if-not
             (lambda (doc)
               (and (or (lifestream-doc-overdue doc)
                        (>= (lifestream-doc-time doc) (if (lifestream-doc-all-day doc) today now)))
                    (or (not lifestream--directory)
                        (string-prefix-p lifestream--directory (lifestream-doc-file doc)))
                    (funcall predicate doc)))
             (append (lifestream--reminders
                      now (lifestream--day-start (1+ lifestream--future-days)))
                     (cdr lifestream--future-cache)))
            (lambda (a b)
              (if (eq (not (lifestream-doc-overdue a)) (not (lifestream-doc-overdue b)))
                  (> (lifestream-doc-time a) (lifestream-doc-time b))
                (lifestream-doc-overdue b)))))))

(defun lifestream--future-heading (doc)
  "Return the heading for DOC, as returned by `lifestream--future'."
  (let* ((time (lifestream-doc-time doc))
         (days (- (time-to-days time) (time-to-days nil)))
         (date (format-time-string "%a %d %b" time)))
    (cond ((lifestream-doc-overdue doc) "Overdue")
          ((= days 0) (concat "Later today · " date))
          ((= days 1) (concat "Tomorrow · " date))
          (t (format "%s · in %d days" date days)))))

(defun lifestream--day-heading (doc)
  "Return the heading for DOC, as returned by `lifestream--select'."
  (let* ((time (lifestream-doc-time doc))
         (days (- (time-to-days nil) (time-to-days time)))
         (date (format-time-string
                (if (equal (format-time-string "%Y" time)
                           (format-time-string "%Y"))
                    "%a %d %b" "%a %d %b %Y")
                time)))
    (pcase days
      (0 (concat "Today · " date))
      (1 (concat "Yesterday · " date))
      (_ date))))

(defun lifestream--glyph (kind key visited)
  "Return the string that marks a document with KIND and KEY.
VISITED means that the document was only visited."
  (let ((provider (car (lifestream--parse-key key))))
    (cond ((cdr (assoc kind lifestream-kind-glyphs)))
          ((and provider (lifestream-provider-glyph provider)))
          (visited "·")
          (t "✎"))))

(defun lifestream--insert-document (doc)
  "Insert a line for DOC, as returned by `lifestream--select'."
  (let* ((id (lifestream-doc-id doc))
         (key (lifestream-doc-key doc))
         (kind (lifestream-doc-kind doc))
         (file (lifestream-doc-file doc))
         (title (lifestream-doc-title doc))
         (time (lifestream-doc-time doc))
         (count (lifestream-doc-count doc))
         (all-day (lifestream-doc-all-day doc))
         (overdue (lifestream-doc-overdue doc))
         (start (point))
         (visited (zerop count)))
    (insert "  " (propertize (cond ((not all-day) (format-time-string "%H:%M" time))
                                   (overdue (format "%4dd"
                                                    (- (time-to-days time)
                                                       (time-to-days nil))))
                                   (t "     "))
                             'face 'lifestream-detail)
            "  " (lifestream--glyph kind key visited) " "
            (propertize (truncate-string-to-width title 48 nil nil t)
                        'face (cond (overdue 'lifestream-overdue)
                                    ((and visited (eq lifestream--visits 'dim))
                                     'lifestream-visit)
                                    (t 'default)))
            (propertize " " 'display '(space :align-to 62))
            (propertize
             (concat (string-pad (if (> count 1) (format "×%d" count) "") 5)
                     (if (equal kind "file") "" (format "[%s] " kind))
                     (if (file-name-absolute-p file)
                         (abbreviate-file-name
                          (if id (file-name-directory file) file))
                       file))
             'face 'lifestream-detail)
            "\n")
    (add-text-properties start (point) (list 'lifestream-document doc
                                             'help-echo file))))

(defun lifestream--document-at-point ()
  "Return the document at point, or signal an error."
  (or (get-text-property (point) 'lifestream-document)
      (user-error "No document here")))

(defun lifestream--goto-document (doc)
  "Move to DOC and return non-nil, if it is shown."
  (goto-char (point-min))
  (let (found)
    (while (and (not (setq found (lifestream--same-document-p
                                  doc (get-text-property
                                       (point) 'lifestream-document))))
                (zerop (forward-line 1))
                (not (eobp))))
    found))

(defun lifestream--reminder-p (doc)
  "Return non-nil if DOC is a reminder that is still in the future."
  (and (lifestream-doc-id doc) (> (lifestream-doc-time doc) (float-time))))

(defun lifestream--same-document-p (a b)
  "Return non-nil if A and B are lines for the same document."
  (and a b
       (if (lifestream-doc-id a)
           (and (eql (lifestream-doc-id a) (lifestream-doc-id b))
                ;; A document can be in the past and have a reminder.
                (eq (lifestream--reminder-p a) (lifestream--reminder-p b)))
         (and (null (lifestream-doc-id b))
              (equal (lifestream-doc-key a) (lifestream-doc-key b))
              (or (stringp (lifestream-doc-key a))
                  ;; The same document can be in the future more than once.
                  (equal (lifestream-doc-time a) (lifestream-doc-time b)))))))

(defun lifestream--insert-documents (docs heading-function)
  "Insert DOCS, grouped under the headings that HEADING-FUNCTION returns."
  (let (last)
    (dolist (doc docs)
      (let ((heading (funcall heading-function doc)))
        (unless (equal heading last)
          (insert (if last "\n" "")
                  (propertize heading 'face 'lifestream-day) "\n")
          (setq last heading)))
      (lifestream--insert-document doc))))

(defvar-local lifestream--shown nil
  "What the buffer shows, as returned by `lifestream--contents'.")

(defun lifestream--contents ()
  "Return what to show, a list (DAY PAST FUTURE).
DAY is today, as headings depend on it."
  (list (time-to-days nil) (lifestream--past) (lifestream--future)))

(defun lifestream--refresh (&optional reset)
  "Redraw the stream, keeping point on the same document.
If RESET is non-nil, move to the present instead."
  (lifestream--flush-quietly)
  (lifestream--draw (lifestream--contents) reset))

(defun lifestream--draw (contents reset)
  "Show CONTENTS, as returned by `lifestream--contents'.
RESET is as in `lifestream--refresh'."
  (setq lifestream--shown contents)
  (let* ((inhibit-read-only t)
         (old (and (not reset) (get-text-property (point) 'lifestream-document)))
         (old-line (line-number-at-pos))
         (empty (bobp))
         (docs (nth 1 contents))
         (more (> (length docs) lifestream--limit))
         (future (nth 2 contents))
         present)
    (erase-buffer)
    (when future
      (lifestream--insert-documents future #'lifestream--future-heading)
      (insert "\n" (propertize (format-time-string "──── now · %H:%M ────")
                               'face 'lifestream-detail)
              "\n\n"))
    (setq present (point))
    (lifestream--insert-documents (take lifestream--limit docs)
                                  #'lifestream--day-heading)
    (cond ((null docs)
           (insert (if (string-blank-p lifestream--filter)
                       "Nothing recorded yet.\n"
                     "Nothing matches.\n")))
          (more (insert (substitute-command-keys
                         "\n\\<lifestream-view-mode-map>\\[lifestream-more] shows older documents\n"))))
    (cond
     ((and old (lifestream--goto-document old)))
     ((or reset empty)
      (goto-char present)
      (when docs (forward-line 1))
      ;; Show the near future above the present.
      (when (eq (window-buffer) (current-buffer))
        (recenter (/ (window-body-height) 3))))
     (t (goto-char (point-min))
        (forward-line (1- old-line))))))

;;;; Live updates

(defvar lifestream--refresh-timer nil
  "Timer that looks for new documents while there are streams.")
(defvar lifestream--refresh-soon-timer nil
  "Timer to update the streams once.")

(defun lifestream--update-window (window)
  "Show new documents in the stream in WINDOW, if there are any.
Keep the same document at the same place in the window, but if it is the
latest one, go on to what is the latest one now."
  (with-selected-window window
    (unless (or (region-active-p) (lifestream--until))
      (let* ((contents (lifestream--contents))
             (doc (get-text-property (point) 'lifestream-document))
             (latest (and doc (lifestream--same-document-p
                               doc (car (nth 1 lifestream--shown)))))
             (column (current-column))
             (line (count-screen-lines (window-start) (line-beginning-position))))
        (unless (equal contents lifestream--shown)
          (lifestream--draw contents nil)
          (when (and latest (nth 1 contents))
            (lifestream--goto-document (car (nth 1 contents))))
          (move-to-column column)
          (recenter (min line (1- (window-body-height)))))))))

(defun lifestream--update ()
  "Show new documents in all visible streams."
  (when (and lifestream-auto-refresh (not (active-minibuffer-window)))
    (lifestream--flush-quietly)
    (dolist (frame (frame-list))
      (when (eq t (frame-visible-p frame))
        (dolist (window (window-list frame 'no-minibuffer))
          (when (with-current-buffer (window-buffer window)
                  (derived-mode-p 'lifestream-view-mode))
            (with-demoted-errors "Lifestream: %S"
              (lifestream--update-window window))))))))

(defun lifestream--update-soon (&rest _)
  "Show new documents as soon as Emacs is idle."
  (when (and lifestream-auto-refresh
             (not (memq lifestream--refresh-soon-timer timer-idle-list)))
    (setq lifestream--refresh-soon-timer
          (run-with-idle-timer 0.2 nil #'lifestream--update))))

(defun lifestream--update-regularly ()
  "Show new documents, unless the user is typing.
If there are no streams any more, stop the timer."
  (cond ((not (cl-some (lambda (buffer)
                         (with-current-buffer buffer
                           (derived-mode-p 'lifestream-view-mode)))
                       (buffer-list)))
         (cancel-timer lifestream--refresh-timer)
         (setq lifestream--refresh-timer nil))
        ((time-less-p 1 (or (current-idle-time) 0))
         (lifestream--update))))

(add-hook 'lifestream--flushed-hook #'lifestream--update-soon)

(defun lifestream--revert (&rest _)
  "Redraw the stream, computing the future again."
  (setq lifestream--future-cache nil)
  (lifestream--refresh))

(defun lifestream--header-line ()
  "Return the header line of the viewer."
  (concat " Lifestream · "
          (if lifestream--directory
              (concat (string-replace "%" "%%" (abbreviate-file-name
                                                lifestream--directory))
                      " · ")
            "")
          (cond (lifestream--around
                 (concat (format-time-string "%a %d %b %H:%M–"
                                             (car lifestream--around))
                         (format-time-string "%H:%M" (cdr lifestream--around))))
                (lifestream--as-of
                 (format-time-string "as of %F" lifestream--as-of))
                (t "now"))
          (if (string-blank-p lifestream--filter) ""
            (concat " · " (propertize (string-replace "%" "%%" lifestream--filter)
                                      'face 'lifestream-day)))
          (if lifestream--visits "" " · without visits")
          (cond ((not lifestream-mode) " · not recording")
                (lifestream-paused " · paused")
                (t ""))))

(autoload 'lifestream-summarize "lifestream-summary" nil t)

(defvar-keymap lifestream-view-mode-map
  :parent special-mode-map
  "RET" #'lifestream-open
  "o"   #'lifestream-open-other-window
  "n"   #'next-line
  "p"   #'previous-line
  "j"   #'lifestream-goto-date
  "."   #'lifestream-goto-now
  "m"   #'lifestream-more
  "f"   #'lifestream-toggle-future
  "/"   #'lifestream-filter
  "w"   #'lifestream-widen
  "i"   #'lifestream-project
  "s"   #'lifestream-save-stream
  "b"   #'lifestream-stream
  "a"   #'lifestream-around
  "+"   #'lifestream-around-more
  "-"   #'lifestream-around-less
  "h"   #'lifestream-history
  "S"   #'lifestream-summarize
  "G"   #'lifestream-search
  "v"   #'lifestream-toggle-visits
  "z"   #'lifestream-snooze
  "D"   #'lifestream-forget
  "P"   #'lifestream-toggle-pause
  "?"   #'lifestream-menu)

;;;; Menu

(require 'transient)

(defun lifestream--menu-state (label on)
  "Return LABEL followed by whether it is ON, for the menu."
  (concat label " "
          (propertize (if on "[on]" "[off]")
                      'face (if on 'transient-value 'transient-inactive-value))))

(transient-define-prefix lifestream-menu ()
  "Show the commands of the stream."
  [["Document"
    ("RET" "Open" lifestream-open)
    ("o" "Open in other window" lifestream-open-other-window)
    ("h" "History" lifestream-history)
    ("z" "Snooze" lifestream-snooze)
    ("D" "Forget" lifestream-forget)]
   ["Time"
    ("." "Now" lifestream-goto-now)
    ("j" "Go to date" lifestream-goto-date)
    ("m" "More, older" lifestream-more :transient t)
    ("f" lifestream-toggle-future :transient t
     :description (lambda () (lifestream--menu-state
                              "Future" lifestream--future-days)))]
   ["Around a time"
    ("a" "Around point" lifestream-around)
    ("+" "Longer" lifestream-around-more :transient t)
    ("-" "Shorter" lifestream-around-less :transient t)]]
  [["Filter"
    ("/" "Filter" lifestream-filter)
    ("w" "Remove last term" lifestream-widen :transient t)
    ("i" "Current project" lifestream-project)
    ("v" lifestream-toggle-visits :transient t
     :description (lambda () (lifestream--menu-state
                              "Visits" lifestream--visits)))]
   ["Streams"
    ("b" "Show saved" lifestream-stream)
    ("s" "Save current" lifestream-save-stream)]
   ["Look back"
    ("S" "Summarize" lifestream-summarize)
    ("G" "Search" lifestream-search)]
   ["Recording"
    ("P" lifestream-toggle-pause :transient t
     :description (lambda () (lifestream--menu-state
                              "Paused" lifestream-paused)))]])

(define-derived-mode lifestream-view-mode special-mode "Lifestream"
  "Major mode for looking at your stream.

\\{lifestream-view-mode-map}"
  :interactive nil
  (setq truncate-lines t
        lifestream--limit lifestream-page-size
        lifestream--visits lifestream-show-visits
        lifestream--future-days lifestream-future-days
        header-line-format '(:eval (lifestream--header-line)))
  (setq-local revert-buffer-function #'lifestream--revert
              bookmark-make-record-function #'lifestream--make-bookmark)
  ;; What happened while the buffer was not visible.
  (add-hook 'window-buffer-change-functions #'lifestream--update-soon nil t)
  (unless lifestream--refresh-timer
    (setq lifestream--refresh-timer
          (run-with-timer lifestream-auto-refresh-seconds
                          lifestream-auto-refresh-seconds
                          #'lifestream--update-regularly)))
  (hl-line-mode 1))

(defun lifestream--show (buffer-name directory &optional filter around)
  "Show the stream in BUFFER-NAME, limited to DIRECTORY if non-nil.
FILTER is as in `lifestream-filter', and AROUND as the variable
`lifestream--around'."
  (pop-to-buffer-same-window (get-buffer-create buffer-name))
  (unless (derived-mode-p 'lifestream-view-mode)
    (lifestream-view-mode))
  (setq lifestream--directory directory
        lifestream--filter (or filter "")
        lifestream--around around
        lifestream--as-of nil
        lifestream--future-cache nil)
  (lifestream--refresh t))

;;;; Filtering

(defvar lifestream--filter-history nil)

(defun lifestream--complete-filter ()
  "Complete the keys and kinds in a filter, for `completion-at-point'."
  (let ((end (point))
        (start (save-excursion
                 (skip-chars-backward "^ \t\n" (minibuffer-prompt-end))
                 (skip-chars-forward "-")
                 (point))))
    (if (save-excursion (goto-char start) (looking-at "kind:"))
        (list (save-excursion (skip-chars-backward "^:,") (point)) end
              (delete-dups
               (append (mapcar #'car (sqlite-select
                                      (lifestream--db)
                                      "SELECT DISTINCT kind FROM documents"))
                       (delq nil (mapcar #'lifestream-provider-kind
                                         lifestream--providers))))
              :exclusive 'no)
      (list start end
            (mapcar (lambda (key) (concat key ":")) lifestream--filter-keys)
            :exclusive 'no))))

(defun lifestream--read-filter ()
  "Read a filter for the current buffer, showing its effect meanwhile."
  (let* ((window (selected-window))
         (buffer (current-buffer))
         (old lifestream--filter)
         (shown old)
         (lifestream--candidates (make-hash-table :test #'equal))
         timer done
         (show (lambda (filter)
                 (when (and (not (equal filter shown))
                            (window-live-p window)
                            (eq buffer (window-buffer window)))
                   (with-selected-window window
                     ;; A date may be incomplete; then change nothing.
                     (when (ignore-errors (lifestream--parse-filter filter))
                       (setq shown filter
                             lifestream--filter filter)
                       (lifestream--refresh t))))))
         (changed (lambda (&rest _)
                    (when timer (cancel-timer timer))
                    (let ((minibuffer (current-buffer)))
                      (setq timer
                            (run-with-idle-timer
                             0.1 nil
                             (lambda ()
                               (when (buffer-live-p minibuffer)
                                 (funcall show
                                          (with-current-buffer minibuffer
                                            (minibuffer-contents-no-properties)))))))))))
    (unwind-protect
        (prog1 (minibuffer-with-setup-hook
                   (lambda ()
                     (add-hook 'after-change-functions changed nil t)
                     (add-hook 'completion-at-point-functions
                               #'lifestream--complete-filter nil t))
                 (read-from-minibuffer
                  "Filter (text, kind: in: since: until: on: -not): "
                  (if (string-blank-p old) "" (concat (string-trim old) " "))
                  (define-keymap :parent minibuffer-local-map
                    "TAB" #'completion-at-point)
                  nil 'lifestream--filter-history))
          (setq done t))
      (when timer (cancel-timer timer))
      (unless done (funcall show old)))))

(defun lifestream-filter (filter)
  "Show only the documents that match FILTER.
Interactively, edit the current filter; the stream changes as you type.

FILTER is a string of terms separated by spaces.  Documents must match all
of them.  Case does not matter.  Terms are:

  TEXT          the title, place or kind contains TEXT
  kind:KIND     the kind is KIND; or one of several, as in kind:mail,web
  in:TEXT       the place contains TEXT: the file name, or for example the
                mail group, feed or web site
  since:DATE    the latest activity was on DATE or later
  until:DATE    show the stream as it was at the end of DATE
  on:DATE       both
  -TERM         TERM does not match

DATE is today, yesterday, tomorrow, 2026-12-31, 2026-12 for a month, or an
age like 3d, 2w, 6m or 1y.  Put double quotes around TEXT that contains
spaces, as in \"two words\" or in:\"My Files\"."
  (interactive (list (lifestream--read-filter)) lifestream-view-mode)
  (lifestream--parse-filter filter)     ; Signal errors first.
  (setq lifestream--filter (string-trim filter)
        lifestream--limit lifestream-page-size)
  (lifestream--refresh t))

(defun lifestream-widen ()
  "Remove the last term of the filter."
  (interactive nil lifestream-view-mode)
  (let ((terms (lifestream--filter-terms lifestream--filter)))
    (unless terms (user-error "No filter"))
    (lifestream-filter (mapconcat (lambda (term) (nth 3 term))
                                  (butlast terms) " "))))

;;;; Saved streams

(declare-function bookmark-get-handler "bookmark" (bookmark-name-or-record))
(declare-function bookmark-maybe-load-default-file "bookmark" ())
(declare-function bookmark-name-from-full-record "bookmark" (bookmark-record))
(declare-function bookmark-prop-get "bookmark" (bookmark-name-or-record prop))
(declare-function bookmark-set "bookmark" (&optional name no-overwrite))
(defvar bookmark-alist)

(defun lifestream--make-bookmark ()
  "Return a bookmark record for the current stream."
  `(,(string-trim (concat "Stream "
                          (if lifestream--directory
                              (concat (file-name-nondirectory
                                       (directory-file-name lifestream--directory))
                                      " ")
                            "")
                          lifestream--filter))
    (handler . lifestream-jump-to-bookmark)
    (filter . ,lifestream--filter)
    (directory . ,lifestream--directory)))

(defun lifestream-save-stream (name)
  "Save the current stream, with its filter and project, as NAME.
It is an ordinary bookmark.  Dates like 7d stay relative."
  (interactive (list (read-string "Save stream as: "
                                  (car (lifestream--make-bookmark))))
               lifestream-view-mode)
  (when lifestream--around
    (user-error "Cannot save this; use a filter with on: instead"))
  (require 'bookmark)
  (when (string-blank-p name) (user-error "A stream needs a name"))
  (bookmark-maybe-load-default-file)
  (when (and (assoc name bookmark-alist)
             (not (y-or-n-p (format "Replace the bookmark %s? " name))))
    (user-error "Not saved"))
  (bookmark-set name)
  (message "Saved as %s; %s" name
           (substitute-command-keys
            "\\<lifestream-view-mode-map>\\[lifestream-stream] opens saved streams")))

;;;; Around a time

(defun lifestream--time-at-point ()
  "Return the time of the line at point, or signal an error."
  (or (get-text-property (point) 'lifestream-time)
      (lifestream-doc-time (lifestream--document-at-point))))

(defun lifestream-around (time)
  "Show everything that was going on around TIME.
Interactively, TIME is that of the document or event at point.  Change the
interval with \\<lifestream-view-mode-map>\\[lifestream-around-more] and \\[lifestream-around-less]."
  (interactive (list (lifestream--time-at-point))
               lifestream-view-mode lifestream-history-mode)
  (when (> time (float-time))
    (user-error "This has not happened yet"))
  (let ((document (get-text-property (point) 'lifestream-document))
        (margin (* 60 lifestream-around-minutes)))
    (lifestream--show "*lifestream: around*" nil ""
                      (cons (- time margin) (+ time margin)))
    (when document
      (lifestream--goto-same document))))

(defun lifestream--goto-same (document)
  "Move to DOCUMENT if it is shown, at whatever time; else do not move."
  (let ((start (point)))
    (unless (and (car document) (lifestream--goto-document document))
      (goto-char start))))

(defun lifestream--scale-around (factor)
  "Multiply the interval shown by `lifestream-around' by FACTOR."
  (unless lifestream--around
    (user-error "Only after `lifestream-around'"))
  (pcase-let* ((`(,start . ,end) lifestream--around)
               (middle (/ (+ start end) 2))
               (margin (max 60 (* factor (/ (- end start) 2)))))
    (setq lifestream--around (cons (- middle margin) (+ middle margin)))
    (lifestream--refresh)))

(defun lifestream-around-more ()
  "Show a longer interval."
  (interactive nil lifestream-view-mode)
  (lifestream--scale-around 2))

(defun lifestream-around-less ()
  "Show a shorter interval."
  (interactive nil lifestream-view-mode)
  (lifestream--scale-around 0.5))

;;;; History of a document

(defvar-local lifestream--history-document nil
  "The document whose history is shown.")

(defconst lifestream--history-gap (* 30 60)
  "Events of the same sort that are this close, in seconds, share a line.")

(defvar-keymap lifestream-history-mode-map
  :parent special-mode-map
  "RET" #'lifestream-open
  "o"   #'lifestream-open-other-window
  "n"   #'next-line
  "p"   #'previous-line
  "a"   #'lifestream-around)

(define-derived-mode lifestream-history-mode special-mode "Lifestream-History"
  "Major mode for the history of a document.

\\{lifestream-history-mode-map}"
  :interactive nil
  (setq truncate-lines t)
  (setq-local revert-buffer-function #'lifestream--refresh-history)
  (hl-line-mode 1))

(defun lifestream--group-events (events)
  "Group EVENTS, a list of (TIME ACTION), latest first.
Return a list of (START END ACTION COUNT).  Do not group across days."
  (let (groups)
    (pcase-dolist (`(,time ,action) events)
      (let ((last (car groups)))
        (if (and last
                 (equal action (nth 2 last))
                 (<= (- (car last) time) lifestream--history-gap)
                 (= (time-to-days time) (time-to-days (car last))))
            (setf (car last) time
                  (nth 3 last) (1+ (nth 3 last)))
          (push (list time time action 1) groups))))
    (nreverse groups)))

(defun lifestream--refresh-history (&rest _)
  "Redraw the history in the current buffer."
  (lifestream--flush-quietly)
  (pcase-let* ((inhibit-read-only t)
               (line (line-number-at-pos))
               (doc lifestream--history-document)
               (id (lifestream-doc-id doc))
               (file (lifestream-doc-file doc))
               (title (lifestream-doc-title doc))
               (events (sqlite-select
                        (lifestream--db)
                        "SELECT time, action FROM events WHERE document = ?
                         ORDER BY time DESC"
                        (list id)))
               (day nil))
    (erase-buffer)
    (insert (propertize title 'face 'bold) "\n"
            (propertize (format "%s · %d events on %d days"
                                (abbreviate-file-name file)
                                (length events)
                                (length (delete-dups
                                         (mapcar (lambda (event)
                                                   (time-to-days (car event)))
                                                 events))))
                        'face 'lifestream-detail)
            "\n")
    (pcase-dolist (`(,start ,end ,action ,count) (lifestream--group-events events))
      (let ((heading (lifestream--day-heading (lifestream--make-doc :time start))))
        (unless (equal heading day)
          (insert "\n" (propertize heading 'face 'lifestream-day) "\n")
          (setq day heading)))
      (let ((from (format-time-string "%H:%M" start))
            (to (format-time-string "%H:%M" end))
            (point (point)))
        (insert "  " (string-pad (if (equal from to) from (concat from "–" to)) 13)
                action (if (> count 1) (format " ×%d" count) "") "\n")
        (put-text-property point (point) 'lifestream-time end)))
    (add-text-properties (point-min) (point-max)
                         (list 'lifestream-document doc))
    (goto-char (point-min))
    (forward-line (1- line))))

(defun lifestream-history ()
  "Show everything recorded about the document at point."
  (interactive nil lifestream-view-mode)
  (let ((doc (lifestream--document-at-point)))
    (unless (lifestream-doc-id doc)
      (user-error "Lifestream does not store this, so there is no history"))
    (pop-to-buffer "*lifestream: history*")
    (lifestream-history-mode)
    (setq lifestream--history-document doc)
    (lifestream--refresh-history)
    (goto-char (point-min))
    (forward-line 4)))

;;;; Opening documents

(defun lifestream--link-target (doc)
  "Return the target of an Org link to DOC, or nil if there is no way to link."
  (pcase-let* ((file (lifestream-doc-file doc))
               (`(,provider . ,id)
                (lifestream--parse-key (lifestream-doc-key doc))))
    (cond ((null provider)
           (and (file-name-absolute-p file)
                (concat "file:" (abbreviate-file-name file))))
          ((lifestream-provider-link provider)
           (funcall (lifestream-provider-link provider) id file))
          ((stringp id)
           (format "lifestream:%s:%s::%s" (lifestream-provider-name provider) id
                   (abbreviate-file-name file))))))

(defun lifestream-follow-link (path &rest _)
  "Open the document that PATH means, from a link of type \"lifestream\".
PATH is PROVIDER:ID::FILE."
  (unless (string-match "\\`\\(\\([^:]+\\):.*?\\)::\\(.*\\)\\'" path)
    (user-error "Not a link to a document: %s" path))
  (let ((key (match-string 1 path))
        (name (match-string 2 path))
        (file (match-string 3 path)))
    (unless (lifestream--provider name)
      (user-error "Turn on `lifestream-%s-mode' to open this" name))
    (lifestream--open
     (lifestream--make-doc :key key :file (if (string-prefix-p "~" file)
                                              (expand-file-name file)
                                            file))
     #'switch-to-buffer-other-window)))

(defun lifestream--current-file (doc)
  "Return the current file name of DOC."
  (pcase-let* ((file (lifestream-doc-file doc))
               (`(,provider . ,id)
                (lifestream--parse-key (lifestream-doc-key doc)))
               (locate (and provider (lifestream-provider-locate provider))))
    (cond ((file-exists-p file) file)
          ((and locate (funcall locate id)))
          (t (user-error "No longer exists: %s" (abbreviate-file-name file))))))

(defun lifestream--open (doc display)
  "Open DOC, showing its buffer with function DISPLAY."
  (pcase-let* ((file (lifestream-doc-file doc))
               (`(,provider . ,id)
                (lifestream--parse-key (lifestream-doc-key doc)))
               (open (and provider (lifestream-provider-open provider)))
               (result (and open (funcall open id file))))
    (cond ((bufferp result) (funcall display result))
          ((markerp result)
           (funcall display (marker-buffer result))
           (unless (<= (point-min) result (point-max)) (widen))
           (goto-char result))
          ((not result)
           (funcall display
                    (find-file-noselect (lifestream--current-file doc)))))))

(defun lifestream-open ()
  "Open the document at point."
  (interactive nil lifestream-view-mode lifestream-history-mode)
  (lifestream--open (lifestream--document-at-point) #'pop-to-buffer-same-window))

(defun lifestream-open-other-window ()
  "Open the document at point in another window."
  (interactive nil lifestream-view-mode lifestream-history-mode)
  (lifestream--open (lifestream--document-at-point)
                    #'switch-to-buffer-other-window))

(declare-function org-read-date "org")

(defun lifestream-goto-date (time)
  "Show the stream as it was at the end of the day of TIME.
If that day is in the future, show the future up to that day."
  (interactive (list (progn (require 'org)
                            (org-read-date nil t nil "Stream as of: ")))
               lifestream-view-mode)
  (let ((days (- (time-to-days time) (time-to-days nil))))
    (setq lifestream--around nil)
    (if (> days 0)
        (progn
          (setq lifestream--as-of nil
                lifestream--future-days days
                lifestream--future-cache nil)
          (lifestream--refresh t)
          (goto-char (point-min)))
      (setq lifestream--as-of (- (lifestream--day-start (1+ days)) 0.001)
            lifestream--limit lifestream-page-size)
      (lifestream--refresh t))))

(defun lifestream-goto-now ()
  "Return to the present."
  (interactive nil lifestream-view-mode)
  (setq lifestream--as-of nil
        lifestream--around nil
        lifestream--limit lifestream-page-size)
  (lifestream--refresh t))

(defun lifestream-toggle-future ()
  "Show or hide the future."
  (interactive nil lifestream-view-mode)
  (setq lifestream--future-days (and (not lifestream--future-days)
                                     (or lifestream-future-days 14))
        lifestream--future-cache nil)
  (lifestream--refresh t))

(defun lifestream-more ()
  "Show more, older documents."
  (interactive nil lifestream-view-mode)
  (cl-incf lifestream--limit lifestream-page-size)
  (lifestream--refresh))

(defun lifestream-toggle-visits ()
  "Show or hide documents that were only visited."
  (interactive nil lifestream-view-mode)
  (setq lifestream--visits
        (and (not lifestream--visits) (or lifestream-show-visits 'dim)))
  (lifestream--refresh))

(defvar org-time-was-given)
(defvar org-read-date-prefer-future)

(defun lifestream--read-snooze-time ()
  "Read when a document is to come back, and return (TIME ALL-DAY).
TIME is a float.  ALL-DAY is non-nil if only a date was given."
  (require 'org)
  (let* ((org-time-was-given nil)
         (org-read-date-prefer-future t)
         (time (org-read-date nil t nil "Bring back on: "
                              (lifestream--day-start 1))))
    (if org-time-was-given
        (list (float-time time) nil)
      (let ((day (decode-time time)))
        (setf (decoded-time-second day) 0
              (decoded-time-minute day) 0
              (decoded-time-hour day) lifestream-snooze-hour
              (decoded-time-dst day) -1
              (decoded-time-zone day) nil)
        (list (float-time (encode-time day)) t)))))

(defun lifestream--delete-reminder (id)
  "Delete the future reminder of the document with ID, if there is one."
  (sqlite-execute (lifestream--db)
                  "DELETE FROM events
                   WHERE document = ? AND action = 'reminder' AND time > ?"
                  (list id (float-time))))

(defun lifestream-snooze (time &optional all-day)
  "Bring the document at point back to the top of the stream at TIME.
Until then, it is also shown in the future.  There is one reminder per
document, so this moves an earlier one.  To cancel it, use
\\<lifestream-view-mode-map>\\[lifestream-forget] there.

Org entries that are not done are scheduled in their file instead.

ALL-DAY means that only the day of TIME was chosen."
  (interactive (progn (lifestream--check-snooze (lifestream--document-at-point))
                      (lifestream--read-snooze-time))
               lifestream-view-mode)
  (let* ((doc (lifestream--document-at-point))
         (parsed (lifestream--parse-key (lifestream-doc-key doc)))
         (snooze (and (car parsed) (lifestream-provider-snooze (car parsed))))
         (now (float-time))
         result)
    (lifestream--check-snooze doc)
    (unless (or (> time now)
                (and snooze all-day (>= time (lifestream--day-start 0))))
      (user-error "That is in the past: %s" (format-time-string "%F %H:%M" time)))
    (when snooze
      (setq result (funcall snooze (cdr parsed) (lifestream-doc-file doc) (lifestream-doc-kind doc)
                            time all-day)))
    (cond ((eq result t))
          ;; It cannot be stored, so there can be no reminder.
          ((and (consp parsed) (not (stringp (cdr parsed))))
           (unless result
             (user-error "This is done already; refresh the stream")))
          ((> time now)
           (lifestream--store-reminder doc time)
           (unless result
             (message "Back on %s: %s" (format-time-string "%a %d %b, %H:%M" time)
                      (lifestream-doc-title doc))))
          ((not result) (user-error "That is in the past")))
    (setq lifestream--future-cache nil)
    (lifestream--refresh)))

(defun lifestream--store-reminder (doc time)
  "Store a reminder of DOC at TIME, instead of an earlier one."
  (let* ((key (lifestream-doc-key doc))
         (key (if (consp key)
                  (format "%s:%s" (lifestream-provider-name (car key))
                          (cdr key))
                key)))
    (lifestream--flush)
    (lifestream--call-in-transaction
     (lambda ()
       (when-let* ((id (caar (sqlite-select
                              (lifestream--db)
                              "SELECT id FROM documents WHERE key = ?"
                              (list key)))))
         (lifestream--delete-reminder id))
       (lifestream--store time "reminder" (list :key key
                                                :kind (lifestream-doc-kind doc)
                                                :file (lifestream-doc-file doc)
                                                :title (lifestream-doc-title doc)))))))

(defun lifestream--check-snooze (doc)
  "Signal an error if DOC cannot be snoozed."
  (pcase-let ((`(,provider . ,id) (lifestream--parse-key (lifestream-doc-key doc))))
    (when (and (null (lifestream-doc-id doc))
               (not (and provider (lifestream-provider-snooze provider)))
               (or (not (stringp id))
                   (lifestream-doc-overdue doc)
                   (> (lifestream-doc-time doc) (float-time))))
      (user-error "This already has a date; change it where it comes from"))))

(defun lifestream-forget ()
  "Delete the history of the document at point.
On a reminder made with `lifestream-snooze', delete only that.
The file itself is not touched.  To keep a file from being recorded
again, add it to `lifestream-exclude'."
  (interactive nil lifestream-view-mode)
  (if (lifestream--reminder-p (lifestream--document-at-point))
      (lifestream--forget-reminder (lifestream--document-at-point))
    (lifestream--forget (lifestream--document-at-point))))

(defun lifestream--forget-reminder (doc)
  "Ask, and delete the reminder of DOC."
  (when (y-or-n-p (format "Cancel the reminder for %s? " (lifestream-doc-title doc)))
    (lifestream--delete-reminder (lifestream-doc-id doc))
    ;; It may have been stored only for the reminder.
    (sqlite-execute (lifestream--db)
                    "DELETE FROM documents WHERE id = ? AND NOT EXISTS
                     (SELECT 1 FROM events WHERE document = documents.id)"
                    (list (lifestream-doc-id doc)))
    (lifestream--refresh)))

(defun lifestream--forget (doc)
  "Ask, and delete the history of DOC."
  (let ((id (lifestream-doc-id doc))
        (key (lifestream-doc-key doc))
        (file (lifestream-doc-file doc))
        (title (lifestream-doc-title doc)))
    (unless id
      (user-error "Lifestream does not store this, so it cannot forget it"))
    (when (y-or-n-p (format "Forget the history of %s? " title))
      ;; A queued event would bring the document back.
      (lifestream--flush)
      (lifestream--call-in-transaction
       (lambda ()
         (sqlite-execute lifestream--db
                         "DELETE FROM events WHERE document = ?" (list id))
         (sqlite-execute lifestream--db
                         "DELETE FROM documents WHERE id = ?" (list id))))
      (remhash file lifestream--last-seen)
      (remhash key lifestream--last-seen)
      (lifestream--refresh))))

(provide 'lifestream-view)
;;; lifestream-view.el ends here
