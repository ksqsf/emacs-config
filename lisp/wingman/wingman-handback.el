;;; wingman-handback.el --- Taking over and handing back  -*- lexical-binding: t; -*-

;;; Commentary:

;; While the user has control the agent may read but not act.  Handing
;; back tells it what changed, as a diff of the project's open files.

;;; Code:

(require 'wingman-core)
(require 'wingman-shell)

(defvar wingman--baseline nil "Alist from buffers to their text when the user took over.")
(defvar wingman--taken-at nil)

(defcustom wingman-explain-function #'wingman-explain-by-agent
  "Function called with a text the user wants explained."
  :type 'function
  :group 'wingman)

(defun wingman-take-over ()
  "Stop the agent from acting, and give the user control.
A command which is already running goes on."
  (interactive)
  (when (eq wingman--state 'taken) (user-error "You already have control"))
  (wingman--set-state 'taken)
  (setq wingman--taken-at (current-time)
        wingman--baseline
        (cl-loop for buffer in (buffer-list)
                 when (and (buffer-file-name buffer) (< (buffer-size buffer) 1000000))
                 collect (cons buffer (wingman--whole-text buffer))))
  (let ((jobs (wingman-shell-running))
        (calls (append (and wingman--current (list wingman--current)) wingman--queue wingman--held)))
    (dolist (call calls)
      (wingman-fail call "The user has taken over, so this was abandoned.  Stop, and wait until they hand back."))
    (message "You have control.%s"
             (if jobs (concat "  Still running: " (string-join jobs "; ")) ""))))

(defun wingman--whole-text (buffer)
  (with-current-buffer buffer
    (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max)))))

(defun wingman--diff (old new name)
  "Return a unified diff between the strings OLD and NEW."
  (let ((a (make-temp-file "wingman" nil nil old)) (b (make-temp-file "wingman" nil nil new)))
    (unwind-protect
        (with-temp-buffer
          (call-process "diff" nil t nil "-u" "--label" name "--label" name a b)
          (buffer-string))
      (delete-file a)
      (delete-file b))))

(defun wingman-hand-back (note)
  "Give control back to the agent, with a NOTE on how to go on."
  (interactive "sHow to go on (may be empty): ")
  (unless (eq wingman--state 'taken) (user-error "The agent has control already"))
  ;; Everyone was stopped, so everyone is told, but only about their project.
  (let ((addressee (unless (string-blank-p note) (wingman--addressee))))
    (dolist (root wingman--roots)
      (wingman--report-handback root (if (equal root addressee) note ""))))
  (setq wingman--baseline nil)
  (wingman--set-state 'running)
  (message "Handed back; tell the agent to go on"))

(defun wingman--report-handback (root note)
  "Tell the agent in ROOT that it may go on, what changed there, and NOTE."
  (let* ((shared (lambda (buffer)
                   (and (buffer-live-p buffer) (wingman-allowed-p buffer root))))
         (diffs (cl-loop for (buffer . old) in wingman--baseline
                         for new = (and (funcall shared buffer) (wingman--whole-text buffer))
                         when (and new (not (equal old new)))
                         concat (wingman--diff old new (buffer-file-name buffer))))
         ;; Files opened since then have no baseline.
         (others (cl-loop for buffer in (buffer-list)
                          when (and (buffer-file-name buffer)
                                    (not (assq buffer wingman--baseline))
                                    (funcall shared buffer)
                                    (or (buffer-modified-p buffer)
                                        (time-less-p wingman--taken-at (with-current-buffer buffer (visited-file-modtime)))))
                          collect (buffer-file-name buffer))))
    (wingman-event root "handed control back.%s  Drop your old plan where it no longer fits.%s%s"
                   (if (string-blank-p note) "" (concat "  They say: " note))
                   (if diffs (concat "\nThey changed:\n" (truncate-string-to-width diffs 12000 nil nil "…")) "")
                   (if others (concat "\nThey may also have changed: " (string-join others ", ")) ""))))

(defun wingman-explain-by-agent (text)
  "Ask the agent to explain TEXT."
  (wingman-event (wingman--addressee) "asks you to explain this, before you go on: %s" text)
  (message "The agent will see your question with its next step"))

(defun wingman-explain (beg end)
  "Explain the text from BEG to END: the region, else the line."
  (interactive (if (use-region-p) (list (region-beginning) (region-end))
                 (list (pos-bol) (pos-eol))))
  (funcall wingman-explain-function (string-trim (buffer-substring-no-properties beg end))))

(provide 'wingman-handback)
;;; wingman-handback.el ends here
