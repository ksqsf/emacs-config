;;; lifestream-org.el --- Org activity for Lifestream  -*- lexical-binding: t; -*-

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

;; `lifestream-org-mode' adds Org entries when you finish, clock or capture
;; them.  For what is planned, see `lifestream-org-agenda-mode'.
;;
;; An entry is identified by its ID property if it has one, otherwise by its
;; file and headings; then it starts a new history when it is renamed or
;; refiled.  Lifestream never changes your files to add IDs.

;;; Code:

(require 'lifestream)

(declare-function org-before-first-heading-p "org" ())
(declare-function org-entry-get "org"
                  (epom property &optional inherit literal-nil))
(declare-function org-fold-show-context "org-fold" (&optional key))
(declare-function org-get-heading "org"
                  (&optional no-tags no-todo no-priority no-comment))
(declare-function org-get-outline-path "org" (&optional with-self use-cache))
(declare-function org-id-find "org-id" (id &optional markerp))
(declare-function org-link-display-format "ol" (s))
(declare-function org-agenda-file-p "org" (&optional file))
(declare-function org-deadline "org" (arg &optional time))
(declare-function org-entry-is-done-p "org" ())
(declare-function org-get-repeat "org" (&optional timestamp))
(declare-function org-schedule "org" (arg &optional time))
(defvar org-capture-last-stored-marker)
(defvar org-clock-out-removed-last-clock)
(defvar org-done-keywords)
(defvar org-note-abort)
(defvar org-outline-regexp-bol)
(defvar org-state)

(defun lifestream-org--path ()
  "Return the headings above and at point, outermost first."
  (mapcar #'substring-no-properties (org-get-outline-path t)))

(defun lifestream-org--describe (kind)
  "Describe the entry at point as a document of KIND."
  (when-let* ((file (buffer-file-name (buffer-base-buffer)))
              ((not (org-before-first-heading-p))))
    (save-excursion
      (save-restriction
        (widen)
        (let ((id (org-entry-get nil "ID")))
          (list :id (prin1-to-string
                     (if id
                         (list 'id id)
                       (cons 'path (lifestream-org--path))))
                :kind kind
                :file file
                :title (org-link-display-format
                        (org-get-heading t t t t))))))))

(defun lifestream-org--done ()
  "Describe the entry at point if it was just done."
  (when (member org-state org-done-keywords)
    (lifestream-org--describe "done")))

(defun lifestream-org--clock-in ()
  "Describe the entry at point, where the clock was started."
  (lifestream-org--describe "clocked"))

(defun lifestream-org--clock-out ()
  "Describe the entry at point, where the clock was stopped."
  (unless (bound-and-true-p org-clock-out-removed-last-clock)
    (lifestream-org--describe "clocked")))

(defun lifestream-org--captured ()
  "Describe the entry that was just captured."
  (when-let* (((not (bound-and-true-p org-note-abort)))
              (buffer (marker-buffer org-capture-last-stored-marker)))
    (with-current-buffer buffer
      (save-excursion
        (save-restriction
          (widen)
          (goto-char org-capture-last-stored-marker)
          (lifestream-org--describe "captured"))))))

(defun lifestream-org--find-path (path file)
  "Return a marker at the first entry with PATH in FILE, or nil.
Unlike `org-find-olp', allow links in headings, and duplicate headings."
  (with-current-buffer (find-file-noselect file)
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (let (found)
          (while (and (not found)
                      (re-search-forward org-outline-regexp-bol nil t))
            (when (equal path (lifestream-org--path))
              (setq found (copy-marker (line-beginning-position)))))
          found)))))

(defun lifestream-org--find (id file)
  "Return a marker at the entry with ID, which was in FILE, or nil."
  (require 'org)
  (pcase (car (read-from-string id))
    (`(id ,id) (require 'org-id)
               (org-id-find id 'marker))
    (`(path . ,path) (and (file-exists-p file)
                          (lifestream-org--find-path path file)))))

(defun lifestream-org--open (id file)
  "Return a marker at the entry with ID, or nil to visit FILE."
  (if-let* ((marker (lifestream-org--find id file)))
      (with-current-buffer (marker-buffer marker)
        (save-excursion
          (save-restriction
            (widen)
            (goto-char marker)
            (org-fold-show-context 'agenda)))
        marker)
    (message "The entry was renamed, moved or deleted")
    nil))

(defun lifestream-org--set-date (property time all-day)
  "Set PROPERTY, SCHEDULED or DEADLINE, of the entry at point to TIME.
If ALL-DAY is non-nil, use only the day, and keep the time of day that the
old date has, if any.  Org keeps repeaters."
  (let* ((old (org-entry-get nil property))
         (clock (cond ((not all-day) (format-time-string "%H:%M" time))
                      ((and old (string-match
                                 "[0-9]\\{1,2\\}:[0-9]\\{2\\}\\(?:-[0-9:]+\\)?" old))
                       (match-string 0 old))))
         (date (concat (format-time-string "%F" time) (and clock " ") clock))
         (repeat (and old (org-get-repeat old))))
    (when (and repeat
               (not (y-or-n-p (format "This repeats (%s).  Move all of it? "
                                      repeat))))
      (user-error "Not changed"))
    (if (equal property "DEADLINE")
        (org-deadline nil date)
      (org-schedule nil date))))

(defun lifestream-org--snooze-at (marker kind time all-day)
  "Give the entry at MARKER the date TIME in its file.
KIND is that of the document, and ALL-DAY as in `lifestream-snooze'.
Return a value for :snooze.  Save the file, unless it had other changes."
  (with-current-buffer (marker-buffer marker)
    (save-excursion
      (save-restriction
        (widen)
        (goto-char marker)
        (cond
         ((org-entry-is-done-p) nil)
         ((equal kind "event")
          (user-error "This is an event, not a task; change its date in the file"))
         (t
          (let ((modified (buffer-modified-p))
                (title (org-link-display-format (org-get-heading t t t t)))
                (property (if (and (equal kind "deadline")
                                   (y-or-n-p "Move the deadline (n: only \
schedule the task)? "))
                              "DEADLINE"
                            "SCHEDULED")))
            (lifestream-org--set-date property time all-day)
            (unless modified (save-buffer))
            (message "%s %s: %s%s"
                     (if (equal property "DEADLINE") "Deadline" "Scheduled")
                     (format-time-string (if all-day "%a %d %b" "%a %d %b, %H:%M")
                                         time)
                     title
                     (if modified " (not saved, the file had other changes)" ""))
            ;; Otherwise, nothing would show the date.
            (if (and (bound-and-true-p lifestream-org-agenda-mode)
                     (org-agenda-file-p
                      (buffer-file-name (buffer-base-buffer))))
                t
              'remind))))))))

(defun lifestream-org--snooze (id file kind time all-day)
  "Schedule the entry with ID, which was in FILE, at TIME.
KIND and ALL-DAY are as in `lifestream-org--snooze-at'."
  (lifestream-org--snooze-at
   (or (lifestream-org--find id file)
       (user-error "The entry was renamed, moved or deleted"))
   kind time all-day))

;;;###autoload (autoload 'lifestream-org-mode "lifestream-org" nil t)
(lifestream-defprovider org
  "Add Org entries to Lifestream when they are done, clocked or captured."
  :glyph "◈"
  :events '((org-after-todo-state-change-hook "done" lifestream-org--done)
            (org-clock-in-hook "clock-in" lifestream-org--clock-in)
            (org-clock-out-hook "clock-out" lifestream-org--clock-out)
            (org-capture-after-finalize-hook "capture"
                                             lifestream-org--captured))
  :open #'lifestream-org--open
  :snooze #'lifestream-org--snooze
  :link (lambda (id file)
          (pcase (car (read-from-string id))
            (`(id ,id) (concat "id:" id))
            (`(path . ,path) (format "file:%s::*%s" (abbreviate-file-name file)
                                     (car (last path)))))))

(provide 'lifestream-org)
;;; lifestream-org.el ends here
