;;; lifestream-elfeed.el --- Feed entries for Lifestream  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  ksqsf

;; Author: ksqsf <i@ksqsf.moe>
;; Keywords: convenience, news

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

;; `lifestream-elfeed-mode' adds the feed entries you read in Elfeed.

;;; Code:

(require 'lifestream)

(declare-function elfeed-db-get-entry "elfeed-db" (id))
(declare-function elfeed-entry-feed "elfeed-db" (entry))
(declare-function elfeed-entry-id "elfeed-db" (entry))
(declare-function elfeed-entry-title "elfeed-db" (entry))
(declare-function elfeed-feed-title "elfeed-db" (feed))
(declare-function elfeed-show-entry "elfeed-show" (entry))
(defvar elfeed-show-entry)

(defun lifestream-elfeed--describe ()
  "Describe the entry shown in the current buffer."
  (when-let* (((derived-mode-p 'elfeed-show-mode))
              (entry elfeed-show-entry))
    (let ((feed (elfeed-entry-feed entry)))
      (list :id (prin1-to-string (elfeed-entry-id entry))
            :title (string-trim (or (elfeed-entry-title entry) "(no title)"))
            :file (or (and feed (elfeed-feed-title feed)) "(unknown feed)")))))

(defun lifestream-elfeed--visible ()
  "Describe the visible entry.
The list of entries may be selected, with the entry next to it."
  (cl-some (lambda (window)
             (with-current-buffer (window-buffer window)
               (lifestream-elfeed--describe)))
           (window-list nil 'no-minibuffer (selected-window))))

(defun lifestream-elfeed--open (id _feed)
  "Show the entry with ID."
  (require 'elfeed)
  (elfeed-show-entry (or (elfeed-db-get-entry (car (read-from-string id)))
                         (user-error "This entry is no longer in Elfeed")))
  t)

;;;###autoload (autoload 'lifestream-elfeed-mode "lifestream-elfeed" nil t)
(lifestream-defprovider elfeed
  "Add feed entries to Lifestream."
  :kind "feed"
  :glyph "◉"
  :events '((elfeed-show-update-hook visit lifestream-elfeed--visible))
  :describe-buffer #'lifestream-elfeed--describe
  :open #'lifestream-elfeed--open)

(provide 'lifestream-elfeed)
;;; lifestream-elfeed.el ends here
