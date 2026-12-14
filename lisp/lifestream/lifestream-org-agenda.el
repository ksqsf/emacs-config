;;; lifestream-org-agenda.el --- Agenda as the future in Lifestream  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  ksqsf

;; Author: ksqsf <i@ksqsf.moe>
;; Keywords: convenience, calendar, outlines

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

;; With `lifestream-org-agenda-mode', Lifestream shows what is scheduled,
;; due or planned in your Org agenda files above the present.  See
;; `lifestream-future-days'.
;;
;; Entries are read from Org each time and never stored.  They are found by
;; Org itself, so options like `org-agenda-show-future-repeats' apply.
;; Unlike in the agenda, entries that are done and early warnings of
;; deadlines are left out.  Overdue entries are shown next to the present.

;;; Code:

(require 'lifestream)

(declare-function calendar-gregorian-from-absolute "calendar" (date))
(declare-function org-agenda-files "org" (&optional unrestricted archives))
(declare-function org-agenda-get-day-entries "org-agenda" (file date &rest args))
(declare-function org-agenda-prepare-buffers "org" (files))
(declare-function org-agenda-reset-markers "org-agenda" ())
(declare-function org-entry-is-done-p "org" ())
(declare-function org-fold-show-context "org-fold" (&optional key))
(declare-function org-get-heading "org"
                  (&optional no-tags no-todo no-priority no-comment))
(declare-function org-link-display-format "ol" (s))
(declare-function org-today "org" ())
(declare-function lifestream-org--snooze-at "lifestream-org"
                  (marker kind time all-day))
(defvar org-agenda-buffer)
(defvar org-agenda-current-date)
(defvar org-agenda-markers)
(defvar org-agenda-new-buffers)

(defconst lifestream-org-agenda--kinds
  '(("deadline" . "deadline")
    ("scheduled" . "scheduled")
    ("past-scheduled" . "scheduled"))
  "Alist from types of agenda entries to kinds of documents.")

(defun lifestream-org-agenda--document (entry day now)
  "Describe the agenda ENTRY that Org shows DAY days after today.
Return nil if it is done, over at time NOW, or only an early warning."
  (when-let* ((marker (or (get-text-property 0 'org-hd-marker entry)
                          (get-text-property 0 'org-marker entry)))
              (buffer (marker-buffer marker)))
    (with-current-buffer buffer
      (save-excursion
        (save-restriction
          (widen)
          (goto-char marker)
          (let* ((kind (or (cdr (assoc (get-text-property 0 'type entry)
                                       lifestream-org-agenda--kinds))
                           "event"))
                 ;; Today's entries include those of other days.  On later
                 ;; days, another date only means that the entry repeats.
                 (date (and (= day 0) (get-text-property 0 'ts-date entry)))
                 (offset (if date (- date (time-to-days nil)) day))
                 (clock (and (= offset day)
                             (get-text-property 0 'time-of-day entry)))
                 (time (lifestream-org-agenda--time offset clock))
                 (overdue (or (< offset 0) (and clock (< time now)))))
            (unless (or (> offset day)
                        (and overdue (equal kind "event"))
                        (org-entry-is-done-p))
              (list :id (copy-marker marker)
                    :kind kind
                    :file (buffer-file-name (buffer-base-buffer))
                    :title (org-link-display-format
                            (or (org-get-heading t t t t) ""))
                    :time time
                    :all-day (not clock)
                    :overdue overdue))))))))

(defun lifestream-org-agenda--time (day clock)
  "Return the time DAY days after today at CLOCK, a number like 1430 or nil."
  (let ((start (lifestream--day-start day)))
    (if (not clock)
        start
      (let ((time (decode-time start)))
        (setf (decoded-time-hour time) (/ clock 100)
              (decoded-time-minute time) (% clock 100)
              (decoded-time-dst time) -1
              (decoded-time-zone time) nil)
        (float-time (encode-time time))))))

(defun lifestream-org-agenda--future (start end)
  "Return the agenda entries from START, the present, until END.
Include overdue ones."
  (require 'org-agenda)
  ;; Leave the state of any existing agenda alone.
  (let ((files (org-agenda-files nil 'ifmode))
        (today (time-to-days nil))
        (day 0) documents
        org-agenda-markers org-agenda-new-buffers
        org-agenda-buffer org-agenda-current-date)
    (org-agenda-prepare-buffers files)
    (unwind-protect
        (while (< (lifestream--day-start day) end)
          (let ((date (calendar-gregorian-from-absolute (+ today day))))
            (dolist (file files)
              (dolist (entry (org-agenda-get-day-entries
                              file date
                              :deadline :scheduled :timestamp :sexp))
                (when-let* ((document (lifestream-org-agenda--document
                                       entry day start)))
                  (push document documents)))))
          (setq day (1+ day)))
      (org-agenda-reset-markers))
    documents))

(defun lifestream-org-agenda--check (marker)
  "Signal an error if MARKER is not valid any more."
  (unless (and (markerp marker) (marker-buffer marker))
    (user-error "The file of this entry was closed; refresh the stream")))

(defun lifestream-org-agenda--snooze (marker _file kind time all-day)
  "Change the date of the entry at MARKER to TIME.
KIND and ALL-DAY are as in `lifestream-org--snooze-at'."
  (lifestream-org-agenda--check marker)
  (require 'lifestream-org)
  (lifestream-org--snooze-at marker kind time all-day))

(defun lifestream-org-agenda--open (marker _file)
  "Reveal the entry at MARKER and return MARKER."
  (lifestream-org-agenda--check marker)
  (with-current-buffer (marker-buffer marker)
    (save-excursion
      (save-restriction
        (widen)
        (goto-char marker)
        (org-fold-show-context 'agenda))))
  marker)

;;;###autoload (autoload 'lifestream-org-agenda-mode "lifestream-org-agenda" nil t)
(lifestream-defprovider org-agenda
  "Show the Org agenda as the future in Lifestream."
  :glyph "◷"
  :future #'lifestream-org-agenda--future
  :open #'lifestream-org-agenda--open
  :snooze #'lifestream-org-agenda--snooze)

(provide 'lifestream-org-agenda)
;;; lifestream-org-agenda.el ends here
