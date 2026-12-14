;;; lifestream-mail.el --- What mail providers for Lifestream share  -*- lexical-binding: t; -*-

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

;; This is not a provider, but a library for those that deal with mail.
;;
;; Mail programs in Emacs all send with Message mode, which runs
;; `message-sent-hook'.  `lifestream-mail-sent' makes sure that only one
;; provider records a message.

;;; Code:

(require 'lifestream)
(require 'subr-x)

(declare-function message-fetch-field "message" (header &optional first))
(declare-function message-narrow-to-headers "message" ())

(defcustom lifestream-mail-search-limit 200
  "How many messages `lifestream-search' finds at most, the latest ones."
  :group 'lifestream
  :type 'natnum)

(defconst lifestream-mail-sent-place "(sent)"
  "Place of sent messages whose folder is not known.")

(defconst lifestream-mail--modes
  '((mu4e-compose-mode . mu4e)
    (notmuch-message-mode . notmuch))
  "Alist from modes for writing mail to the provider they belong to.")

(defun lifestream-mail-name (addresses)
  "Return the first name, or else address, in the header value ADDRESSES.
ADDRESSES is already decoded, so a name may contain characters that the
parsers for raw headers do not accept."
  (let ((addresses (string-trim (or addresses ""))))
    (cond ((string-match "\\`\"\\([^\"]+\\)\"[ \t\n]*<" addresses)
           (match-string 1 addresses))
          ((string-match "\\`\\([^\"<,]*[^\"<, \t\n]\\)[ \t\n]*<" addresses)
           (match-string 1 addresses))
          ((string-match "\\`<?\\([^<>, \t\n]+\\)" addresses)
           (match-string 1 addresses))
          (t "?"))))

(defun lifestream-mail-document (id subject arrow person place)
  "Describe the message with ID and SUBJECT in PLACE.
ARROW says whether it came from or went to PERSON, a name.  Return nil if
there is no ID."
  (when (and id (not (string-empty-p id)))
    (list :id id
          :file place
          :title (format "%s %s %s"
                         (if (member subject '(nil "")) "(no subject)" subject)
                         arrow person))))

(defun lifestream-mail--sender ()
  "Return the name of the provider to record a message from this buffer.
Gnus stands in for the others when they are off."
  (let ((name (cdr (cl-assoc-if #'derived-mode-p lifestream-mail--modes))))
    (if (and name
             (lifestream--provider name)
             (lifestream--provider-enabled-p (lifestream--provider name)))
        name
      'gnus)))

(defun lifestream-mail-sent (provider)
  "Describe the message just sent from this buffer, if PROVIDER is to do so.
Except for Gnus, the ID is without angle brackets."
  (when (eq provider (lifestream-mail--sender))
    (save-excursion
      (save-restriction
        (message-narrow-to-headers)
        (let ((id (message-fetch-field "Message-ID")))
          (lifestream-mail-document
           (if (and id (not (eq provider 'gnus)))
               (string-trim id "[ \t\n<]+" "[ \t\n>]+")
             id)
           (message-fetch-field "Subject")
           "→"
           (lifestream-mail-name (or (message-fetch-field "To")
                                     (message-fetch-field "Newsgroups")))
           (or (message-fetch-field "Gcc") lifestream-mail-sent-place)))))))

(defun lifestream-mail-query (words)
  "Return arguments for mu and notmuch to find mail with all of WORDS."
  (mapcar (lambda (word) (format "\"%s\"" (string-replace "\"" " " word)))
          words))

(defun lifestream-mail-read-json ()
  "Return the JSON array in the current buffer as lists and alists, or nil."
  ;; Headers can have bytes that are not valid text, nor JSON.
  (goto-char (point-min))
  (while (re-search-forward (format "[%c-%c]" #x3fff80 #x3fffff) nil t)
    (replace-match "\N{REPLACEMENT CHARACTER}" t t))
  (goto-char (point-min))
  (when (re-search-forward "^\\[" nil t)
    (goto-char (match-beginning 0))
    (json-parse-buffer :object-type 'alist :array-type 'list
                       :null-object nil :false-object nil)))

(provide 'lifestream-mail)
;;; lifestream-mail.el ends here
