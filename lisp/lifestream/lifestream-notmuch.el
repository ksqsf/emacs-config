;;; lifestream-notmuch.el --- Mail in notmuch for Lifestream  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  ksqsf

;; Author: ksqsf <i@ksqsf.moe>
;; Keywords: convenience, mail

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

;; `lifestream-notmuch-mode' adds the messages you read and send with
;; notmuch.  Of a thread, the message at point is recorded a while after the
;; thread was shown or selected.
;;
;; Only the Message-ID, subject, the other party's name and the tags are
;; stored.  To leave out messages by their tags, add regexps to
;; `lifestream-exclude'.

;;; Code:

(require 'lifestream)
(require 'lifestream-mail)

(declare-function notmuch-show "notmuch-show"
                  (thread-id &optional elide-toggle parent-buffer
                             query-context buffer-name))
(declare-function notmuch-show-get-header "notmuch-show" (header &optional props))
(declare-function notmuch-show-get-message-id "notmuch-show" (&optional bare))
(declare-function notmuch-show-get-tags "notmuch-show" ())
(declare-function notmuch-id-to-query "notmuch-lib" (id))

(defun lifestream-notmuch--describe ()
  "Describe the message at point in the current buffer."
  (when (derived-mode-p 'notmuch-show-mode)
    ;; Being read is not a place.
    (let ((tags (remove "unread" (notmuch-show-get-tags))))
      (lifestream-mail-document
       (notmuch-show-get-message-id t)
       (notmuch-show-get-header :Subject)
       "←"
       (lifestream-mail-name (notmuch-show-get-header :From))
       (if tags (string-join tags " ") "notmuch")))))

(defun lifestream-notmuch--visible ()
  "Describe the visible message."
  (lifestream-visible #'lifestream-notmuch--describe))

(defun lifestream-notmuch--sent ()
  "Describe the message that was just sent."
  (lifestream-mail-sent 'notmuch))

(defun lifestream-notmuch--open (id _tags)
  "Show the thread of the message with ID."
  (require 'notmuch)
  (notmuch-show (notmuch-id-to-query id))
  t)

;;;###autoload (autoload 'lifestream-notmuch-mode "lifestream-notmuch" nil t)
(lifestream-defprovider notmuch
  "Add mail read and sent with notmuch to Lifestream."
  :kind "mail"
  :glyph "✉"
  :events '((notmuch-show-hook visit lifestream-notmuch--visible)
            (message-sent-hook "send" lifestream-notmuch--sent))
  :describe-buffer #'lifestream-notmuch--describe
  :open #'lifestream-notmuch--open
  :link (lambda (id _tags) (concat "notmuch:id:" id)))

(provide 'lifestream-notmuch)
;;; lifestream-notmuch.el ends here
