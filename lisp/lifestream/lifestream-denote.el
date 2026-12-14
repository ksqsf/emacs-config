;;; lifestream-denote.el --- Denote notes for Lifestream  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  ksqsf

;; Author: ksqsf <i@ksqsf.moe>
;; Keywords: convenience, files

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

;; With `lifestream-denote-mode', Lifestream shows Denote notes by title
;; and tracks them by identifier, so a note keeps its history when it is
;; renamed.

;;; Code:

(require 'lifestream)

(declare-function denote-file-is-note-p "denote" (file))
(declare-function denote-file-type "denote" (file))
(declare-function denote-get-path-by-id "denote" (id))
(declare-function denote-retrieve-filename-identifier "denote" (file))
(declare-function denote-retrieve-title-or-filename "denote" (file type))

(defun lifestream-denote--describe (file)
  "Describe FILE if it is a Denote note.
Do nothing until Denote is loaded."
  (when (and (featurep 'denote) (denote-file-is-note-p file))
    (let ((title (and (file-readable-p file)
                      (denote-retrieve-title-or-filename
                       file (denote-file-type file)))))
      (list :id (denote-retrieve-filename-identifier file)
            :title (if (member title '(nil ""))
                       (file-name-nondirectory file)
                     title)))))

(defun lifestream-denote--locate (id)
  "Return the current file of the note with ID."
  (when (require 'denote nil t)
    (denote-get-path-by-id id)))

;;;###autoload (autoload 'lifestream-denote-mode "lifestream-denote" nil t)
(lifestream-defprovider denote
  "Make Lifestream recognize Denote notes."
  :kind "note"
  :describe-file #'lifestream-denote--describe
  :locate #'lifestream-denote--locate
  :link (lambda (id _file) (concat "denote:" id)))

(provide 'lifestream-denote)
;;; lifestream-denote.el ends here
