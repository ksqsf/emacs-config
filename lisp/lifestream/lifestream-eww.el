;;; lifestream-eww.el --- Web pages for Lifestream  -*- lexical-binding: t; -*-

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

;; `lifestream-eww-mode' adds the web pages you read in EWW.  The address
;; and title of a page are stored.  To leave out sites, add regexps that
;; match their host names to `lifestream-exclude'.

;;; Code:

(require 'lifestream)
(require 'url-parse)

(defvar eww-data)

(defun lifestream-eww--describe ()
  "Describe the page shown in the current buffer."
  (when-let* (((derived-mode-p 'eww-mode))
              (url (plist-get eww-data :url))
              (parsed (url-generic-parse-url url))
              ((member (url-type parsed) '("http" "https"))))
    ;; Different places in a page are the same page.
    (setf (url-target parsed) nil)
    (let ((title (string-trim (or (plist-get eww-data :title) ""))))
      (list :id (url-recreate-url parsed)
            :title (if (string-empty-p title) url title)
            :file (or (url-host parsed) "")))))

(defun lifestream-eww--open (url _host)
  "Show the page at URL."
  (eww url)
  t)

;;;###autoload (autoload 'lifestream-eww-mode "lifestream-eww" nil t)
(lifestream-defprovider eww
  "Add web pages to Lifestream."
  :kind "web"
  :glyph "◍"
  :events '((eww-after-render-hook visit lifestream-eww--describe))
  :describe-buffer #'lifestream-eww--describe
  :open #'lifestream-eww--open
  :link (lambda (url _host) url))

(provide 'lifestream-eww)
;;; lifestream-eww.el ends here
