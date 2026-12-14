;;; lifestream-worklog.el --- Write down what you did  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  ksqsf

;; Author: ksqsf <i@ksqsf.moe>
;; Keywords: convenience, outlines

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

;; `lifestream-worklog' inserts what you did on a day into the current Org
;; buffer, by project: tasks done, commits, sessions of coding agents, notes
;; and files.  What you only looked at is left out.
;;
;; In an entry of denote-journal, it is about the day of that entry.

;;; Code:

(require 'lifestream-view)
(require 'lifestream-summary)
(require 'org)

(declare-function denote-journal-file-is-journal-p "ext:denote-journal" (file))

(defcustom lifestream-worklog-heading "Worklog"
  "Title of the heading that `lifestream-worklog' writes under."
  :group 'lifestream
  :type 'string)

(defcustom lifestream-worklog-exclude-kinds '("terminal")
  "Kinds of documents to leave out of worklogs."
  :group 'lifestream
  :type '(repeat string))

(defconst lifestream-worklog--labels
  '(("agent" . "Agents") ("note" . "Notes") ("file" . "Files") ("mail" . "Mail sent")
    ("captured" . "Tasks added"))
  "Alist from kinds to the label of the list item that has all of them.
They come in this order, before others.")

;;;; What was done

(defun lifestream-worklog--actions (start end)
  "Return a hash table from document IDs to actions from START until END.
Leave out visits."
  (let ((actions (make-hash-table)))
    (pcase-dolist (`(,id ,action)
                   (sqlite-select (lifestream--db)
                                  "SELECT DISTINCT document, action FROM events
                                   WHERE time >= ? AND time < ?
                                     AND action <> 'visit'"
                                  (list start end)))
      (push action (gethash id actions)))
    actions))

(defun lifestream-worklog--documents (start end)
  "Return what was worked on from START until END, two floats, oldest first.
Each element is a list (KIND DOC)."
  (lifestream--flush-quietly)
  (let ((actions (lifestream-worklog--actions start end))
        (own (and buffer-file-name (expand-file-name buffer-file-name)))
        (docs (with-temp-buffer
                (setq lifestream--around (cons start (- end 0.001)))
                (lifestream--candidates (- end 0.001) nil)))
        found)
    (dolist (doc docs found)
      (let* ((done (gethash (lifestream-doc-id doc) actions))
             (kind (lifestream-doc-kind doc))
             ;; The kind of an Org entry is that of the last action ever.
             (kind (cond ((member "done" done) "done")
                         ((or (member "clock-in" done) (member "clock-out" done))
                          "clocked")
                         ((member "capture" done) "captured")
                         (t kind))))
        (unless (or (member kind lifestream-worklog-exclude-kinds)
                    ;; Only a reminder came up.
                    (equal done '("reminder"))
                    (and own (equal own (lifestream-doc-file doc))
                         (equal (lifestream-doc-kind doc) kind)
                         (member kind '("file" "note"))))
          (push (list kind doc) found))))))

(defun lifestream-worklog--projects (entries)
  "Group ENTRIES, from `lifestream-worklog--documents', by project.
Return a list of (NAME . ENTRIES), those with most entries first, and last
those that belong to no directory, with the name \"Other\"."
  (let ((cache (make-hash-table :test #'equal)) groups)
    (dolist (entry entries)
      (let ((root (lifestream-summary--project-root (cadr entry) cache)))
        (push entry (alist-get (or root "") groups nil nil #'equal))))
    (setq groups (sort groups (lambda (a b) (> (length a) (length b)))))
    (let* ((name (lambda (root)
                   (if (file-equal-p root "~/") "~"
                     (file-name-nondirectory (directory-file-name root)))))
           (names (mapcar (lambda (group)
                            (and (not (equal (car group) ""))
                                 (funcall name (car group))))
                          groups))
           (other (assoc "" groups)))
      (append
       (cl-loop for (root . entries) in groups
                for name in names
                when name
                collect (cons (if (> (cl-count name names :test #'equal) 1)
                                  (abbreviate-file-name root)
                                name)
                              (nreverse entries)))
       (and other (list (cons "Other" (reverse (cdr other)))))))))

;;;; Writing

(defun lifestream-worklog--agents (docs)
  "Return text for DOCS, sessions of agents.
Those without a name are only counted."
  (let (named (unnamed 0))
    (dolist (doc docs)
      (let ((title (lifestream-doc-title doc)))
        (if (or (string-match-p " · [0-9a-f]\\{8\\}\\'" title)
                (not (string-match "\\`\\(.*?\\) · \\(.*\\)\\'" title)))
            (cl-incf unnamed)
          (let ((name (match-string 2 title))
                (program (match-string 1 title)))
            (push (format "%s (%s)" (lifestream-summary--link doc name) program)
                  named)))))
    (string-join
     (append (nreverse named)
             (and (> unnamed 0)
                  (list (format "%d unnamed" unnamed))))
     "; ")))

(defun lifestream-worklog--items (entries)
  "Return Org list items for ENTRIES of one project."
  (let ((of (lambda (kind)
              (cl-loop for (k doc) in entries
                       when (equal k kind) collect doc)))
        (link #'lifestream-summary--link))
    (concat
     (mapconcat (lambda (doc) (format "- DONE %s\n" (funcall link doc)))
                (funcall of "done") "")
     (mapconcat (lambda (doc) (format "- Worked on %s\n" (funcall link doc)))
                (funcall of "clocked") "")
     (mapconcat (lambda (doc) (format "- %s\n" (funcall link doc)))
                (funcall of "commit") "")
     (mapconcat
      (lambda (kind)
        (if-let* ((docs (funcall of kind)))
            (format "- %s: %s\n"
                    (or (cdr (assoc kind lifestream-worklog--labels))
                        (capitalize kind))
                    (if (equal kind "agent")
                        (lifestream-worklog--agents docs)
                      (mapconcat link docs ", ")))
          ""))
      (cl-set-difference
       (delete-dups (append (mapcar #'car lifestream-worklog--labels)
                            (mapcar #'car entries)))
       '("done" "clocked" "commit") :test #'equal)
      ""))))

(defun lifestream-worklog--text (entries level)
  "Return ENTRIES as Org text, with headings of LEVEL for projects."
  (mapconcat (pcase-lambda (`(,name . ,entries))
               (concat (make-string level ?*) " " name "\n"
                       (lifestream-worklog--items entries)))
             (lifestream-worklog--projects entries) ""))

(defun lifestream-worklog--goto-heading ()
  "Move to the heading for worklogs, and return non-nil if there is one."
  (goto-char (point-min))
  (let (found)
    (while (and (not found) (re-search-forward org-outline-regexp-bol nil t))
      (setq found (equal lifestream-worklog-heading
                         (org-get-heading t t t t))))
    (beginning-of-line)
    found))

(defun lifestream-worklog--day ()
  "Return the day that the current buffer is about, as a time.
This is the day of the journal entry, or else today."
  (if (and buffer-file-name
           (require 'denote-journal nil t)
           (denote-journal-file-is-journal-p buffer-file-name)
           (string-match "\\`\\([0-9]\\{4\\}\\)\\([0-9]\\{2\\}\\)\\([0-9]\\{2\\}\\)T"
                         (file-name-nondirectory buffer-file-name)))
      (let ((name (file-name-nondirectory buffer-file-name)))
        (encode-time (list 0 0 12
                           (string-to-number (match-string 3 name))
                           (string-to-number (match-string 2 name))
                           (string-to-number (match-string 1 name))
                           nil -1 nil)))
    (current-time)))

;;;###autoload
(defun lifestream-worklog (from to)
  "Insert what you did from the day of FROM to that of TO, by project.
Both are times.  Interactively, they are the day of the journal entry in
the current buffer, or else today; with a prefix argument, ask for them.

It goes under the heading `lifestream-worklog-heading', at the end of the
buffer if there is none yet.  If there is one, replace its text."
  (interactive
   (if current-prefix-arg
       (let ((from (org-read-date nil t nil "Worklog from: ")))
         (list from (org-read-date nil t nil "Until the end of: ")))
     (let ((day (lifestream-worklog--day))) (list day day)))
   org-mode)
  (unless (derived-mode-p 'org-mode)
    (user-error "This works in Org buffers"))
  (barf-if-buffer-read-only)
  (let* ((days (lambda (time) (- (time-to-days time) (time-to-days nil))))
         (entries (lifestream-worklog--documents
                   (lifestream--day-start (funcall days from))
                   (lifestream--day-start (1+ (funcall days to)))))
         (level 1))
    (unless entries
      (user-error "Nothing was recorded then"))
    (save-excursion
      (save-restriction
        (widen)
        (if (lifestream-worklog--goto-heading)
            (let ((end (save-excursion (org-end-of-subtree t t) (point)))
                  (start (save-excursion (org-end-of-meta-data) (point))))
              (setq level (org-current-level)
                    start (min start end))
              (unless (or (string-blank-p (buffer-substring start end))
                          (y-or-n-p (format "Replace the text under \"%s\"? "
                                            lifestream-worklog-heading)))
                (user-error "Not changed"))
              (delete-region start end)
              (goto-char start)
              (unless (bolp) (insert "\n")))
          (goto-char (point-max))
          (unless (bolp) (insert "\n"))
          (insert "* " lifestream-worklog-heading "\n"))
        (insert (lifestream-worklog--text entries (1+ level)))))
    (message "Inserted a worklog of %d documents" (length entries))))

(provide 'lifestream-worklog)
;;; lifestream-worklog.el ends here
