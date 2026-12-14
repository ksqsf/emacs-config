;;; lifestream-mu4e.el --- Mail in mu4e for Lifestream  -*- lexical-binding: t; -*-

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

;; `lifestream-mu4e-mode' adds the messages you read and send with mu4e.
;;
;; Only the Message-ID, subject, the other party's name and the maildir are
;; stored.  To leave out maildirs, add regexps to `lifestream-exclude'; they
;; are written without the first slash, as in "\\`work/".

;;; Code:

(require 'lifestream)
(require 'lifestream-mail)

(declare-function mu4e-message-field "mu4e-message" (msg field))
(declare-function mu4e-view-message-with-message-id "mu4e-view" (msgid))
(defvar mu4e--view-message)

(defun lifestream-mu4e--describe ()
  "Describe the message shown in the current buffer."
  (when-let* (((derived-mode-p 'mu4e-view-mode))
              (message (bound-and-true-p mu4e--view-message)))
    (let ((from (car (mu4e-message-field message :from)))
          ;; With the slash, it would look like a file name.
          (maildir (string-remove-prefix
                    "/" (mu4e-message-field message :maildir))))
      (lifestream-mail-document
       (mu4e-message-field message :message-id)
       (mu4e-message-field message :subject)
       "←"
       (or (plist-get from :name) (plist-get from :email) "?")
       (if (string-empty-p maildir) "mu4e" maildir)))))

(defun lifestream-mu4e--visible ()
  "Describe the visible message."
  (lifestream-visible #'lifestream-mu4e--describe))

(defun lifestream-mu4e--sent ()
  "Describe the message that was just sent."
  (lifestream-mail-sent 'mu4e))

(defun lifestream-mu4e--open (id _maildir)
  "Show the message with ID."
  (require 'mu4e)
  (mu4e-view-message-with-message-id id)
  t)

;;;###autoload (autoload 'lifestream-mu4e-mode "lifestream-mu4e" nil t)
(lifestream-defprovider mu4e
  "Add mail read and sent with mu4e to Lifestream."
  :kind "mail"
  :glyph "✉"
  :events '((mu4e-view-rendered-hook visit lifestream-mu4e--visible)
            (message-sent-hook "send" lifestream-mu4e--sent))
  :describe-buffer #'lifestream-mu4e--describe
  :open #'lifestream-mu4e--open
  :link (lambda (id _maildir) (concat "mu4e:msgid:" id)))

(provide 'lifestream-mu4e)
;;; lifestream-mu4e.el ends here
