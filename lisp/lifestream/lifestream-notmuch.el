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
;; `lifestream-search' searches all mail that notmuch knows, not only these.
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

(defvar notmuch-command)

(defun lifestream-notmuch--document (id subject from tags)
  "Describe the message with ID, SUBJECT and TAGS from FROM."
  ;; Being read is not a place.
  (let ((tags (remove "unread" tags)))
    (lifestream-mail-document
     id subject "←" (lifestream-mail-name from)
     (if tags (string-join tags " ") "notmuch"))))

(defun lifestream-notmuch--describe ()
  "Describe the message at point in the current buffer."
  (when (derived-mode-p 'notmuch-show-mode)
    (lifestream-notmuch--document
     (notmuch-show-get-message-id t)
     (notmuch-show-get-header :Subject)
     (notmuch-show-get-header :From)
     (notmuch-show-get-tags))))

(defun lifestream-notmuch--search (words directory)
  "Return jobs that search mail for WORDS, or none if DIRECTORY is non-nil."
  (when-let* (((not directory))
              (program (executable-find (or (bound-and-true-p notmuch-command)
                                            "notmuch"))))
    (list (cons `(,program "show" "--format=json" "--body=false"
                           "--entire-thread=false" "--sort=newest-first"
                           ,(format "--limit=%d" lifestream-mail-search-limit)
                           "--" ,@(lifestream-mail-query words))
                #'lifestream-notmuch--found))))

(defun lifestream-notmuch--found ()
  "Return the messages that notmuch listed in the current buffer."
  (let (found)
    (named-let walk ((node (lifestream-mail-read-json)))
      ;; Threads are nested lists; messages are alists.
      (cond ((not (consp node)))
            ((and (consp (car node)) (symbolp (caar node)) (caar node))
             (let-alist node
               (when-let* ((.match)
                           (document (lifestream-notmuch--document
                                      .id .headers.Subject .headers.From .tags)))
                 (push (list (append (list :time (float .timestamp) :recorded t)
                                     document))
                       found))))
            (t (mapc (lambda (child) (walk child)) node))))
    ;; The limit for notmuch is that of threads.
    (take lifestream-mail-search-limit
          (sort found (lambda (a b) (> (plist-get (car a) :time)
                                       (plist-get (car b) :time)))))))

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
  :search #'lifestream-notmuch--search
  :open #'lifestream-notmuch--open
  :link (lambda (id _tags) (concat "notmuch:id:" id)))

(provide 'lifestream-notmuch)
;;; lifestream-notmuch.el ends here
