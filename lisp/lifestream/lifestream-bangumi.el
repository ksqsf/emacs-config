;;; lifestream-bangumi.el --- Bangumi discussions for Lifestream  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  ksqsf

;; Author: ksqsf <i@ksqsf.moe>
;; Keywords: convenience, hypermedia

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

;; `lifestream-bangumi-mode' adds what you read on Bangumi with
;; bangumi.el: topics, the comments on episodes and subjects, and
;; reviews.  Each is stored with its address, its title and the subject
;; or group it belongs to, and opens in Emacs again from Lifestream.

;;; Code:

(require 'lifestream)

(declare-function bangumi-open-url "bangumi" (url))
(defvar bangumi--thread)
(defvar bangumi--comments-subject)
(defvar bangumi-web-server)

(defun lifestream-bangumi--describe ()
  "Describe the Bangumi thread or comments shown in the current buffer."
  (cond
   ((and (derived-mode-p 'bangumi-thread-mode)
         (plist-get bangumi--thread :title))
    (list :id (plist-get bangumi--thread :url)
          :title (plist-get bangumi--thread :title)
          :file (or (plist-get bangumi--thread :subtitle) "Bangumi")))
   ((and (derived-mode-p 'bangumi-comments-mode) bangumi--comments-subject)
    (pcase-let ((`(,id ,title) bangumi--comments-subject))
      (list :id (format "%s/subject/%d/comments" bangumi-web-server id)
            :title (format "Comments on %s" title)
            :file title)))))

(defun lifestream-bangumi--open (url _parent)
  "Show URL, in Emacs if bangumi.el can."
  (require 'bangumi)
  (bangumi-open-url url)
  t)

;;;###autoload (autoload 'lifestream-bangumi-mode "lifestream-bangumi" nil t)
(lifestream-defprovider bangumi
  "Add what you read on Bangumi to Lifestream."
  :kind "bangumi"
  :glyph "◐"
  :describe-buffer #'lifestream-bangumi--describe
  :open #'lifestream-bangumi--open
  :link (lambda (url _parent) url))

(provide 'lifestream-bangumi)
;;; lifestream-bangumi.el ends here
