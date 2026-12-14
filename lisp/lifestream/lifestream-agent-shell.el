;;; lifestream-agent-shell.el --- agent-shell sessions for Lifestream  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  ksqsf

;; Author: ksqsf <i@ksqsf.moe>
;; Keywords: convenience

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

;; `lifestream-agent-shell-mode' adds agent-shell sessions, one document per
;; session.  It records that you sent a prompt, not the prompt itself.

;;; Code:

(require 'lifestream)

(declare-function agent-shell-resume-session "agent-shell" (session-id))
(declare-function agent-shell-session-id "agent-shell")
(declare-function agent-shell-shell-buffer "agent-shell")
(declare-function agent-shell-subscribe-to "agent-shell")
(declare-function map-elt "map")
(declare-function map-nested-elt "map" (map keys &optional default))
(defvar agent-shell--state)

(defun lifestream-agent-shell--describe ()
  "Describe the session of the current agent-shell or viewport buffer."
  (cond
   ((derived-mode-p 'agent-shell-mode)
    (when-let* ((id (agent-shell-session-id)))
      (lifestream-agent-document
       "agent-shell" id
       (map-nested-elt agent-shell--state '(:session :title)))))
   ((derived-mode-p '(agent-shell-viewport-edit-mode
                      agent-shell-viewport-view-mode))
    (when-let* ((buffer (agent-shell-shell-buffer :no-error t :no-create t))
                ((not (eq buffer (current-buffer)))))
      (with-current-buffer buffer (lifestream-agent-shell--describe))))))

(defvar-local lifestream-agent-shell--subscribed nil)
(defvar-local lifestream-agent-shell--pending nil
  "Non-nil if a prompt was sent before the session had an ID.")

(defun lifestream-agent-shell--on-event (event)
  "Handle EVENT, a symbol, in the current agent-shell buffer."
  (when (eq event 'input-submitted)
    (setq lifestream-agent-shell--pending t))
  (when (and lifestream-agent-shell--pending
             (memq event '(input-submitted init-finished turn-complete)))
    (when-let* ((document (lifestream-agent-shell--describe)))
      (setq lifestream-agent-shell--pending nil)
      (lifestream-record 'agent-shell "input" document))))

(defun lifestream-agent-shell--watch ()
  "Follow the events of the current agent-shell buffer.
The subscription is kept when the provider is turned off, but then
`lifestream-record' ignores it."
  (unless lifestream-agent-shell--subscribed
    (setq lifestream-agent-shell--subscribed t)
    (let ((buffer (current-buffer)))
      (agent-shell-subscribe-to
       :shell-buffer buffer
       :on-event
       (lambda (event)
         (when (buffer-live-p buffer)
           (with-demoted-errors "Lifestream: %S"
             (with-current-buffer buffer
               (lifestream-agent-shell--on-event
                (map-elt event :event))))))))))

(defun lifestream-agent-shell--enable ()
  "Follow all agent-shell buffers, present and future."
  (add-hook 'agent-shell-mode-hook #'lifestream-agent-shell--watch)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (derived-mode-p 'agent-shell-mode)
        (lifestream-agent-shell--watch)))))

(defun lifestream-agent-shell--disable ()
  "Do not follow new agent-shell buffers."
  (remove-hook 'agent-shell-mode-hook #'lifestream-agent-shell--watch))

(defun lifestream-agent-shell--open (id directory)
  "Return the buffer of session ID, or offer to resume it in DIRECTORY."
  (or (cl-find-if (lambda (buffer)
                    (with-current-buffer buffer
                      (and (derived-mode-p 'agent-shell-mode)
                           (equal id (agent-shell-session-id)))))
                  (buffer-list))
      (let ((default-directory directory))
        (unless (y-or-n-p "This session is not open.  Resume it? ")
          (user-error "Not resumed"))
        (require 'agent-shell)
        (agent-shell-resume-session id)
        t)))

;;;###autoload (autoload 'lifestream-agent-shell-mode "lifestream-agent-shell" nil t)
(lifestream-defprovider agent-shell
  "Add agent-shell sessions to Lifestream."
  :kind "agent"
  :describe-buffer #'lifestream-agent-shell--describe
  :open #'lifestream-agent-shell--open
  :enable #'lifestream-agent-shell--enable
  :disable #'lifestream-agent-shell--disable)

(provide 'lifestream-agent-shell)
;;; lifestream-agent-shell.el ends here
