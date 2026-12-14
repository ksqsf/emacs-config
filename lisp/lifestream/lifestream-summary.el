;;; lifestream-summary.el --- Summarize a Lifestream  -*- lexical-binding: t; -*-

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

;; `lifestream-summarize' condenses the stream being shown, with its filter,
;; into an overview.  It can be copied as Org text, e.g. for a journal.
;;
;; Activity means events other than visits.  It says how often you saved,
;; sent or committed something, not how long you worked: Lifestream does not
;; know that.  So projects are sorted by the days you were active in them.

;;; Code:

(require 'lifestream-view)

(declare-function org-link-make-string "ol" (link &optional description))

(defcustom lifestream-summary-length 10
  "Maximum number of lines in each section of a summary."
  :group 'lifestream
  :type 'natnum)

(cl-defstruct (lifestream-summary-row (:copier nil)
                                      (:constructor lifestream-summary--row))
  "A line of a summary.
DOC is the document it is about, or else FILTER and DIRECTORY say which
stream it is about.  BAR is a number to show as a bar, between 0 and 1."
  text detail bar doc filter directory)

;;;; Collecting

(defun lifestream-summary--documents ()
  "Return all documents of the stream in the current buffer."
  (let ((predicate (car (lifestream--parse-filter lifestream--filter))))
    (cl-remove-if-not predicate
                      (lifestream--candidates (lifestream--until) nil))))

(defun lifestream-summary--events (docs since until)
  "Return the events of DOCS between SINCE and UNTIL.
Each is a list (DOC TIME ACTION).  Documents without a stored event have
one, at their time."
  (let ((by-id (make-hash-table)) (seen (make-hash-table)) events)
    (dolist (doc docs)
      (if (lifestream-doc-id doc)
          (puthash (lifestream-doc-id doc) doc by-id)
        (push (list doc (lifestream-doc-time doc) (lifestream-doc-kind doc)) events)))
    (pcase-dolist (`(,id ,time ,action)
                   (sqlite-select (lifestream--db)
                                  "SELECT document, time, action FROM events
                                   WHERE time >= ? AND time <= ?
                                     AND action <> 'reminder'"
                                  (list (or since 0) until)))
      (when-let* ((doc (gethash id by-id)))
        (puthash id t seen)
        (push (list doc time action) events)))
    (maphash (lambda (id doc)
               (unless (gethash id seen)
                 (push (list doc (lifestream-doc-time doc) (lifestream-doc-kind doc)) events)))
             by-id)
    events))

(defun lifestream-summary--project-root (doc cache)
  "Return the root of the project of DOC, or its directory, or nil.
CACHE is a hash table."
  (let ((file (lifestream-doc-file doc)))
    (when (file-name-absolute-p file)
      (let ((default-directory (file-name-directory file)))
        (with-memoization (gethash default-directory cache)
          (if (file-directory-p default-directory)
              (lifestream-project-directory)
            default-directory))))))

(defun lifestream-summary--group (events function)
  "Group EVENTS by the value of FUNCTION, called with each; ignore nil.
Return a list of (VALUE DOCUMENTS ACTIVITY DAYS), the last three being
numbers: how many documents, events other than visits, and days with such
events.  Those with most days, then most activity, come first."
  (let ((table (make-hash-table :test #'equal)) groups)
    (dolist (event events)
      (when-let* ((value (funcall function event)))
        (push event (gethash value table))))
    (maphash
     (lambda (value events)
       (let ((active (cl-remove "visit" events :key #'caddr :test #'equal)))
         (push (list value
                     (length (delete-dups (mapcar #'lifestream-summary--identity
                                                  events)))
                     (length active)
                     (length (delete-dups
                              (mapcar (lambda (event) (time-to-days (cadr event)))
                                      active))))
               groups)))
     table)
    (sort groups (lambda (a b)
                   (if (= (nth 3 a) (nth 3 b))
                       (> (nth 2 a) (nth 2 b))
                     (> (nth 3 a) (nth 3 b)))))))

(defun lifestream-summary--identity (event)
  "Return a value that identifies the document of EVENT."
  (let ((doc (car event)))
    (or (lifestream-doc-id doc)
        (let ((key (lifestream-doc-key doc)))
          (if (consp key) (cdr key) key)))))

(defun lifestream-summary--count (number noun)
  "Return text for NUMBER of NOUN, with a plural s if needed."
  (format "%d %s%s" number noun (if (= number 1) "" "s")))

(defun lifestream-summary--group-detail (group)
  "Return the text that describes the numbers in GROUP."
  (pcase-let ((`(,_ ,documents ,activity ,days) group))
    (string-join
     (delq nil (list (lifestream-summary--count documents "document")
                     (and (> activity 0) (format "×%d" activity))
                     (and (> days 1) (lifestream-summary--count days "day"))))
     " · ")))

(defun lifestream-summary--limit (rows)
  "Return the first ROWS, and one that says how many are left out."
  (let ((more (- (length rows) lifestream-summary-length)))
    (if (<= more 1)
        rows
      (append (take lifestream-summary-length rows)
              (list (lifestream-summary--row
                     :text (format "… and %d more" more)))))))

;;;; Sections

(defun lifestream-summary--add-filter (filter &rest terms)
  "Return FILTER with TERMS added; dates in TERMS replace those in FILTER."
  (let ((old (lifestream--filter-terms filter)))
    (when (cl-some (lambda (term) (string-match-p "\\`\\(?:on\\|since\\):" term))
                   terms)
      (setq old (cl-remove-if (lambda (term)
                                (and (not (car term))
                                     (member (nth 1 term) '("on" "since" "until"))))
                              old)))
    (string-join (append (mapcar (lambda (term) (nth 3 term)) old) terms) " ")))

(defun lifestream-summary--projects (events filter)
  "Return rows for the projects of EVENTS.  FILTER is that of the stream."
  (let ((cache (make-hash-table :test #'equal)))
    (mapcar (lambda (group)
              (lifestream-summary--row
               :text (file-name-nondirectory (directory-file-name (car group)))
               :detail (lifestream-summary--group-detail group)
               :filter filter :directory (car group)))
            (lifestream-summary--group
             events
             (lambda (event)
               (lifestream-summary--project-root (car event) cache))))))

(defun lifestream-summary--kinds (events filter directory)
  "Return rows for the kinds of EVENTS.
FILTER and DIRECTORY are those of the stream."
  (mapcar (lambda (group)
            (lifestream-summary--row
             :text (car group)
             :detail (lifestream-summary--group-detail group)
             :filter (lifestream-summary--add-filter
                      filter (concat "kind:" (car group)))
             :directory directory))
          (lifestream-summary--group events (lambda (event)
                                                 (lifestream-doc-kind (car event))))))

(defun lifestream-summary--periods (events filter directory)
  "Return rows for the days, weeks or months of EVENTS, latest first.
FILTER and DIRECTORY are those of the stream."
  (let* ((times (mapcar #'cadr events))
         (span (- (time-to-days (apply #'max times))
                  (time-to-days (apply #'min times))))
         (unit (cond ((<= span 31) 'day) ((<= span 180) 'week) (t 'month)))
         (groups (lifestream-summary--group
                  events
                  (lambda (event)
                    (let ((time (cadr event)))
                      (pcase unit
                        ('day (format-time-string "%F" time))
                        ('month (format-time-string "%Y-%m" time))
                        ;; The Monday before; at noon, to be safe from
                        ;; changes to and from summer time.
                        ('week
                         (let ((day (decode-time time)))
                           (setf (decoded-time-hour day) 12
                                 (decoded-time-day day)
                                 (- (decoded-time-day day)
                                    (% (+ 6 (decoded-time-weekday day)) 7))
                                 (decoded-time-dst day) -1
                                 (decoded-time-zone day) nil)
                           (format-time-string "%F" (encode-time day)))))))))
         (most (apply #'max 1 (mapcar #'caddr groups))))
    (mapcar
     (lambda (group)
       (let* ((start (car (lifestream--parse-date (car group))))
              (noon (+ start 43200)))
         (lifestream-summary--row
          :text (pcase unit
                  ('day (format-time-string "%a %d %b" start))
                  ('week (concat (format-time-string "%d %b–" start)
                                 (format-time-string "%d %b" (+ noon (* 6 86400)))))
                  ('month (format-time-string "%b %Y" start)))
          :detail (lifestream-summary--group-detail
                   ;; The number of days says nothing about a day.
                   (if (eq unit 'day) (append (take 3 group) '(1)) group))
          :bar (/ (float (caddr group)) most)
          :directory directory
          :filter (if (eq unit 'week)
                      (lifestream-summary--add-filter
                       filter (concat "since:" (car group))
                       (concat "until:" (format-time-string
                                         "%F" (+ noon (* 6 86400)))))
                    (lifestream-summary--add-filter
                     filter (concat "on:" (car group)))))))
     (sort groups (lambda (a b) (string> (car a) (car b)))))))

(defun lifestream-summary--doc-row (doc &optional detail)
  "Return a row for DOC with DETAIL."
  (lifestream-summary--row :text (lifestream-doc-title doc) :detail detail :doc doc))

(defun lifestream-summary--finished (docs kind)
  "Return rows for those of DOCS that are of KIND."
  (cl-loop for doc in docs
           when (equal kind (lifestream-doc-kind doc))
           collect (lifestream-summary--doc-row
                    doc (format-time-string "%d %b" (lifestream-doc-time doc)))))

(defun lifestream-summary--active (docs events)
  "Return two lists of rows for DOCS: most active, and only visited.
EVENTS are their events.  Leave out documents that are not stored, as they
happen only once."
  (let ((by-id (make-hash-table)) active visited)
    (dolist (doc docs) (when (lifestream-doc-id doc) (puthash (lifestream-doc-id doc) doc by-id)))
    (dolist (group (lifestream-summary--group events #'caar))
      (let ((doc (gethash (car group) by-id)))
        (if (> (nth 2 group) 0)
            (push (lifestream-summary--doc-row
                   doc (string-join
                        (cons (format "×%d" (nth 2 group))
                              (and (> (nth 3 group) 1)
                                   (list (lifestream-summary--count (nth 3 group) "day"))))
                        " · "))
                  active)
          (push doc visited))))
    (cons (nreverse active)
          (mapcar #'lifestream-summary--doc-row
                  (sort visited (lambda (a b) (> (lifestream-doc-time a) (lifestream-doc-time b))))))))

(defun lifestream-summary--compute ()
  "Summarize the stream that the variables of the current buffer describe.
Return a list of (TITLE SUBTITLE SECTIONS), where each section is a list
\(TITLE . ROWS), or nil if the stream is empty."
  (lifestream--flush-quietly)
  (pcase-let* ((docs (lifestream-summary--documents))
               (`(,_ ,_ ,since) (lifestream--parse-filter lifestream--filter))
               (since (if lifestream--around
                          (max (car lifestream--around) (or since 0))
                        since))
               (events (lifestream-summary--events
                        docs since (or (lifestream--until) (float-time))))
               ;; Other streams cannot show the interval, but they can
               ;; show the end of it.
               (filter (if lifestream--as-of
                           (lifestream-summary--add-filter
                            lifestream--filter
                            (format-time-string "until:%F" lifestream--as-of))
                         lifestream--filter)))
    (when events
      (pcase-let* ((times (mapcar #'cadr events))
                   (start (apply #'min times))
                   (end (apply #'max times))
                   (`((,_ ,documents ,activity ,days))
                    (lifestream-summary--group events #'always))
                   (`(,active . ,visited) (lifestream-summary--active docs events)))
        (list
         (string-join
          (delq nil (list "Summary"
                          (and lifestream--directory
                               (abbreviate-file-name lifestream--directory))
                          (and (not (string-blank-p filter)) filter)))
          " · ")
         (format "%s · %s · activity ×%d on %s"
                 (let ((from (format-time-string "%d %b %Y" start))
                       (to (format-time-string "%d %b %Y" end)))
                   (if (equal from to) from (concat from "–" to)))
                 (lifestream-summary--count documents "document")
                 activity
                 (lifestream-summary--count days "day"))
         (cl-remove-if-not
          #'cdr
          (list
           (cons "Projects" (and (not lifestream--directory)
                                 (lifestream-summary--limit
                                  (lifestream-summary--projects events filter))))
           (cons "Over time" (lifestream-summary--periods
                              events filter lifestream--directory))
           (cons "Kinds" (lifestream-summary--kinds
                          events filter lifestream--directory))
           (cons "Done" (lifestream-summary--limit
                         (lifestream-summary--finished docs "done")))
           (cons "Commits" (lifestream-summary--limit
                            (lifestream-summary--finished docs "commit")))
           (cons "Most active" (lifestream-summary--limit active))
           (cons "Only visited" (lifestream-summary--limit visited)))))))))

;;;; Showing

(defvar-local lifestream-summary--data nil
  "What `lifestream-summary--compute' returned.")

(defvar-keymap lifestream-summary-mode-map
  :parent special-mode-map
  "RET" #'lifestream-summary-open
  "n"   #'next-line
  "p"   #'previous-line
  "w"   #'lifestream-summary-copy)

(define-derived-mode lifestream-summary-mode special-mode "Lifestream-Summary"
  "Major mode for a summary of a stream.

\\{lifestream-summary-mode-map}"
  :interactive nil
  (setq truncate-lines t)
  (setq-local revert-buffer-function #'lifestream-summary--refresh)
  (hl-line-mode 1))

(defun lifestream-summary--insert-row (row)
  "Insert a line for ROW."
  (let ((start (point))
        (bar (lifestream-summary-row-bar row)))
    (insert "  " (truncate-string-to-width (lifestream-summary-row-text row)
                                           48 nil nil t))
    (when bar
      (insert (propertize " " 'display '(space :align-to 20))
              (propertize (make-string (ceiling (* 30 bar)) ?█)
                          'face 'lifestream-day)))
    (when-let* ((detail (lifestream-summary-row-detail row)))
      (insert (propertize " " 'display '(space :align-to 52))
              (propertize detail 'face 'lifestream-detail)))
    (insert "\n")
    (add-text-properties
     start (point)
     (list 'lifestream-summary-row row
           'lifestream-document (lifestream-summary-row-doc row)))))

(defun lifestream-summary--refresh (&rest _)
  "Compute and show the summary in the current buffer."
  (let ((inhibit-read-only t)
        (line (line-number-at-pos)))
    (setq lifestream-summary--data (lifestream-summary--compute))
    (erase-buffer)
    (pcase lifestream-summary--data
      ('nil (insert "Nothing to summarize.\n"))
      (`(,title ,subtitle ,sections)
       (insert (propertize title 'face 'bold) "\n"
               (propertize subtitle 'face 'lifestream-detail) "\n")
       (pcase-dolist (`(,title . ,rows) sections)
         (insert "\n" (propertize title 'face 'lifestream-day) "\n")
         (mapc #'lifestream-summary--insert-row rows))))
    (goto-char (point-min))
    (forward-line (1- line))))

;;;###autoload
(defun lifestream-summarize ()
  "Summarize the stream being shown, as far as it is filtered.
Elsewhere, summarize the last week."
  (interactive)
  (pcase-let ((`(,directory ,filter ,as-of ,around ,visits)
               (if (derived-mode-p 'lifestream-view-mode)
                   (list lifestream--directory lifestream--filter
                         lifestream--as-of lifestream--around lifestream--visits)
                 (list nil "since:6d" nil nil t))))
    (pop-to-buffer "*lifestream: summary*")
    (lifestream-summary-mode)
    (setq lifestream--directory directory
          lifestream--filter filter
          lifestream--as-of as-of
          lifestream--around around
          lifestream--visits visits)
    (lifestream-summary--refresh)
    (goto-char (point-min))
    (forward-line 4)))

(defun lifestream-summary-open ()
  "Open the document at point, or the stream that the line is about."
  (interactive nil lifestream-summary-mode)
  (let ((row (or (get-text-property (point) 'lifestream-summary-row)
                 (user-error "Nothing here"))))
    (cond ((lifestream-summary-row-doc row) (lifestream-open))
          ((lifestream-summary-row-filter row)
           (lifestream--show "*lifestream: part*"
                             (lifestream-summary-row-directory row)
                             (lifestream-summary-row-filter row)
                             lifestream--around))
          (t (user-error "Filter the stream to see them")))))

;;;; Copying

(defun lifestream-summary--link (doc)
  "Return an Org link to DOC, or only its title if there is no way to link."
  (pcase-let* ((file (lifestream-doc-file doc))
               (title (lifestream-doc-title doc))
               (`(,provider . ,id)
                (lifestream--parse-key (lifestream-doc-key doc)))
               (link (and provider (lifestream-provider-link provider)))
               (target (if provider
                           (and link (funcall link id file))
                         (concat "file:" (abbreviate-file-name file)))))
    (if target (org-link-make-string target title) title)))

(defun lifestream-summary--org ()
  "Return the summary in the current buffer as Org text."
  (require 'ol)
  (pcase-let ((`(,title ,subtitle ,sections) lifestream-summary--data))
    (concat
     title "\n" subtitle "\n"
     (mapconcat
      (lambda (section)
        (concat "- " (car section) "\n"
                (mapconcat
                 (lambda (row)
                   (let ((doc (lifestream-summary-row-doc row))
                         (detail (lifestream-summary-row-detail row)))
                     (concat "  - " (if doc (lifestream-summary--link doc)
                                      (lifestream-summary-row-text row))
                             (if detail (format " (%s)" detail) "")
                             "\n")))
                 (cdr section) "")))
      sections ""))))

(defun lifestream-summary-copy ()
  "Copy the summary as Org text, with links."
  (interactive nil lifestream-summary-mode)
  (unless lifestream-summary--data (user-error "Nothing to copy"))
  (kill-new (lifestream-summary--org))
  (message "Copied the summary as Org text"))

(provide 'lifestream-summary)
;;; lifestream-summary.el ends here
