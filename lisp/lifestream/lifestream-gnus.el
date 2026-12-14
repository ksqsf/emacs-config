;;; lifestream-gnus.el --- Mail and news for Lifestream  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  ksqsf

;; Author: ksqsf <i@ksqsf.moe>
;; Keywords: convenience, mail, news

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

;; `lifestream-gnus-mode' adds the articles you read in Gnus, and the
;; messages you send from Message mode.
;;
;; Articles are identified by Message-ID.  Only that, the subject, the
;; other party's name and the group are stored.  Reading follows the visit
;; options of Lifestream, e.g. `lifestream-visit-delay'.  To leave out
;; groups, add regexps to `lifestream-exclude'.

;;; Code:

(require 'lifestream)
(require 'lifestream-mail)
(require 'subr-x)

(declare-function gnus-find-method-for-group "gnus" (group &optional info))
(declare-function mail-header-from "nnheader" (header))
(declare-function mail-header-id "nnheader" (header))
(declare-function mail-header-subject "nnheader" (header))
(declare-function nnselect-article-group "nnselect" (article))
(declare-function org-gnus-follow-link "ol-gnus" (&optional group article))
(defvar gnus-article-buffer)
(defvar gnus-article-current)
(defvar gnus-current-headers)
(defvar gnus-summary-buffer)

(defun lifestream-gnus--current-article ()
  "Describe the article that Gnus is showing."
  (when (get-buffer-window gnus-article-buffer 'visible)
    (with-current-buffer gnus-summary-buffer
      (pcase gnus-article-current
        ((and `(,group . ,number)
              (guard (and gnus-current-headers (stringp group)
                          (not (string-prefix-p "nndraft:" group)))))
         ;; Search results are temporary; store the group of origin.
         (when (and (natnump number)
                    (eq 'nnselect (car (gnus-find-method-for-group group))))
           (setq group (or (nnselect-article-group number) group)))
         (lifestream-mail-document (mail-header-id gnus-current-headers)
                                   (mail-header-subject gnus-current-headers)
                                   "←"
                                    (lifestream-mail-name
                                     (mail-header-from gnus-current-headers))
                                    group))))))

(defun lifestream-gnus--sent-message ()
  "Describe the message that was just sent, unless by another mail program."
  (lifestream-mail-sent 'gnus))

(defun lifestream-gnus--open (id group)
  "Show the message with ID in GROUP, starting Gnus if needed."
  (when (equal group lifestream-mail-sent-place)
    (user-error "The group of this sent message is not known"))
  (require 'ol-gnus)
  (org-gnus-follow-link group id)
  t)

;;;###autoload (autoload 'lifestream-gnus-mode "lifestream-gnus" nil t)
(lifestream-defprovider gnus
  "Add mail and news to Lifestream."
  :kind "mail"
  :glyph "✉"
  :events '((gnus-article-prepare-hook visit lifestream-gnus--current-article)
            (message-sent-hook "send" lifestream-gnus--sent-message))
  :open #'lifestream-gnus--open
  :link (lambda (id group)
          (unless (equal group lifestream-mail-sent-place)
            (format "gnus:%s#%s" group (string-trim id "<" ">")))))

(provide 'lifestream-gnus)
;;; lifestream-gnus.el ends here
