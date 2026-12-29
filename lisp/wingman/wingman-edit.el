;;; wingman-edit.el --- Reading and editing buffers  -*- lexical-binding: t; -*-

;;; Commentary:

;; An edit is previewed in overlays, then written in one undoable step.
;; It names the text it replaces.  That text is checked again right
;; before writing, so what the user typed in the meantime always wins.

;;; Code:

(require 'wingman-core)

(defcustom wingman-edit-max-lines 80
  "The most lines one edit may insert or replace."
  :type 'integer
  :group 'wingman)

(defcustom wingman-preview-line-delay 0.07
  "Seconds between two lines of a preview."
  :type 'number
  :group 'wingman)

(defcustom wingman-preview-hold 0.6
  "Seconds a complete preview stays before it is written."
  :type 'number
  :group 'wingman)

(defvar-local wingman--own-tick nil
  "Modification tick at which all unsaved changes were the agent's.")

(defvar wingman--edits nil
  "Recent edits as (BEG END TEXT ROOT), to notice when the user changes them.")

;;;; Reading

(wingman-deftool "emacs_read_buffer" read
    ((buffer string "Buffer name, or file name relative to the project")
     (start_line integer "First line, default 1" :optional)
     (end_line integer "Last line, default start_line + 199" :optional))
    "Read lines of a buffer or file, including unsaved changes.  Returns the `tick' needed to edit it.  Each line is prefixed by its number and a tab."
    (call)
  (let ((buffer (wingman-resolve call (wingman-arg call 'buffer))))
    (with-current-buffer buffer
      (save-excursion
        (save-restriction
          (widen)
          (let* ((total (line-number-at-pos (point-max)))
                 (from (max 1 (min total (wingman-arg call 'start_line 1))))
                 (to (max from (min total (wingman-arg call 'end_line (+ from 199)))))
                 (beg (progn (goto-char (point-min)) (forward-line (1- from)) (point)))
                 (end (progn (forward-line (- to from)) (line-end-position)))
                 (n (1- from)))
            (wingman-describe call (format "%s:%d-%d" (buffer-name) from to) buffer beg)
            (wingman-show buffer beg)
            (wingman-flash buffer beg end)
            (wingman-done
             call (format "%s  lines %d-%d of %d  tick %d%s\n%s"
                          (or buffer-file-name (buffer-name)) from to total
                          (buffer-chars-modified-tick)
                          (if (and buffer-file-name (buffer-modified-p)) "  (unsaved changes)" "")
                          (mapconcat (lambda (line) (format "%d\t%s" (cl-incf n) line))
                                     (split-string (buffer-substring-no-properties beg end) "\n")
                                     "\n")))))))))

;;;; Editing

(defun wingman--locate (old line)
  "Return the bounds of OLD in the widened buffer, starting on LINE if given.
An empty OLD stands for the end of the buffer."
  (if (string-empty-p old)
      (cons (point-max) (point-max))
    (save-excursion
      (goto-char (point-min))
      (let ((case-fold-search nil) found)
        (while (search-forward old nil t)
          (let ((beg (match-beginning 0)))
            (when (or (null line) (= line (line-number-at-pos beg)))
              (push (cons beg (match-end 0)) found))
            (goto-char (1+ beg))))
        (cond ((null found)
               (error "old_text not found%s; read the buffer again"
                      (if line (format " on line %d" line) "")))
              ((cdr found)
               (error "old_text occurs %d times; add context or pass `line'" (length found)))
              (t (car found)))))))

(defun wingman--trim (old new)
  "Return (PREFIX . SUFFIX), the lengths of whole lines OLD and NEW share."
  (let* ((max (min (length old) (length new)))
         (prefix (or (cl-loop for i below max
                              unless (eq (aref old i) (aref new i)) return i)
                     max))
         (_ (while (and (> prefix 0) (/= (aref old (1- prefix)) ?\n))
              (cl-decf prefix)))
         (rest (- max prefix))
         (suffix (or (cl-loop for i from 1 to rest
                              unless (eq (aref old (- (length old) i))
                                         (aref new (- (length new) i)))
                              return (1- i))
                     rest)))
    ;; Start the suffix at the beginning of a line.
    (while (and (> suffix 0)
                (let ((i (- (length old) suffix)))
                  (not (or (= i 0) (eq (aref old (1- i)) ?\n)))))
      (cl-decf suffix))
    (cons prefix suffix)))

(wingman-deftool "emacs_edit_buffer" write
    ((buffer string "Buffer name, or file name relative to the project.  A new file is created")
     (old_text string "Exact text to replace, without line numbers.  Empty: append at the end of the buffer")
     (new_text string "Replacement text")
     (tick integer "The tick from your last read or edit of this buffer; not needed for a new file" :optional)
     (line integer "Line where old_text starts, if it occurs more than once" :optional)
     (save boolean "Save afterwards, default true.  Never saves the user's own unsaved changes" :optional))
    "Replace text in a buffer, while the user watches.  Make small edits, one logical piece at a time, and look at the result before going on.  The user undoes an edit in one step."
    (call)
  (let* ((old (wingman-arg call 'old_text))
         (new (wingman-arg call 'new_text))
         (tick (wingman-arg call 'tick))
         (buffer (wingman-resolve call (wingman-arg call 'buffer) t)))
    (dolist (text (list old new))
      (when (> (length (split-string text "\n")) (1+ wingman-edit-max-lines))
        (error "More than %d lines at once; work in smaller pieces" wingman-edit-max-lines)))
    (when (equal old new) (error "old_text and new_text are the same"))
    (with-current-buffer buffer
      (save-restriction
        (widen)
        (when buffer-read-only (error "The buffer is read-only"))
        (unless (verify-visited-file-modtime)
          (error "The file changed on disk; ask the user to revert the buffer"))
        (unless (or tick (= (buffer-size) 0))
          (error "Read the buffer first, and pass its tick"))
        ;; An append names no text, so only the tick can vouch for it.
        (when (and (string-empty-p old) tick (/= tick (buffer-chars-modified-tick)))
          (error "The buffer changed; read its end again"))
        (let* ((bounds (wingman--locate old (wingman-arg call 'line)))
               (trim (wingman--trim old new))
               (beg (copy-marker (car bounds) t))
               (end (copy-marker (cdr bounds)))
               (overlay (make-overlay (+ beg (car trim)) (- end (cdr trim)))))
          (overlay-put overlay 'face 'wingman-removed)
          (overlay-put overlay 'priority 100)
          (setf (wingman-call-cancel call)
                (lambda () (delete-overlay overlay) (set-marker beg nil) (set-marker end nil)))
          (wingman-describe call (format "%s:%d" (buffer-name) (line-number-at-pos (overlay-start overlay)))
                            buffer (overlay-start overlay))
          (wingman-show buffer (overlay-start overlay))
          (wingman--preview call buffer beg end old new trim overlay))))))

(defun wingman--check-unchanged (buffer beg end old)
  "Signal an error unless BEG to END in BUFFER still reads OLD."
  (unless (buffer-live-p buffer) (error "The buffer was killed"))
  (with-current-buffer buffer
    (save-restriction
      (widen)
      (unless (if (string-empty-p old)
                  (= (max beg end) (point-max))
                (and (<= beg end) (equal old (buffer-substring-no-properties beg end))))
        (error "Not applied: the user changed this text meanwhile.  Read it again")))))

(defun wingman--preview (call buffer beg end old new trim overlay)
  "Show the edit line by line, then commit it."
  (let* ((text (substring new (car trim) (- (length new) (cdr trim))))
         (lines (split-string text "\n"))
         (shown "")
         ;; However slow, stay well below the tool timeout of the agent.
         (delay (min (wingman-delay wingman-preview-line-delay) (/ 20.0 (length lines))))
         (commit (lambda ()
                   (wingman-guard call
                     (wingman--check-unchanged buffer beg end old)
                     (wingman--commit call buffer beg old new trim))))
         play)
    (setq play
          (lambda ()
            (wingman--check-unchanged buffer beg end old)
            (if lines
                (progn
                  (setq shown (concat shown (pop lines) (and lines "\n")))
                  (overlay-put overlay 'after-string (propertize shown 'face 'wingman-added))
                  (wingman-later call delay play))
              (if (eq wingman-pacing 'step)
                  (progn
                    (setf (wingman-call-approve call) commit)
                    (wingman-wait call "Not applied: the user has not approved this edit yet.")
                    (wingman--narrate call (format "%s to apply" (wingman-hint 'wingman-step))))
                (wingman-later call (wingman-delay wingman-preview-hold) commit)))))
    (if (eq wingman-pacing 'fast) (funcall commit) (funcall play))))

(defun wingman--commit (call buffer beg old new trim)
  "Write the edit at BEG in BUFFER as one undo step, and reply to CALL."
  (with-current-buffer buffer
    (wingman--note-changed-edits)
    (let* ((ours (or (not (buffer-modified-p))
                     (eql wingman--own-tick (buffer-chars-modified-tick))))
           (start (+ (if (string-empty-p old) (1+ (buffer-size)) beg) (car trim)))
           (text (substring new (car trim) (- (length new) (cdr trim))))
           (stop (copy-marker (+ start (- (length old) (car trim) (cdr trim))) t))
           saved from to)
      (funcall (wingman-call-cancel call))
      (setf (wingman-call-cancel call) nil)
      (save-restriction
        (widen)
        (save-excursion
          (undo-boundary)
          (atomic-change-group
            (goto-char start)
            (delete-region start stop)
            (insert text))
          (undo-boundary)
          (setq start (copy-marker start))
          (when ours
            (setq wingman--own-tick (buffer-chars-modified-tick))
            (when (and buffer-file-name
                       (not (eq (alist-get 'save (wingman-call-args call)) :false)))
              (condition-case err
                  (let ((save-silently t) (inhibit-message t))
                    (save-buffer)
                    (setq saved t))
                (error (setq saved (error-message-string err))))))
          ;; Saving may have reformatted the buffer.
          (wingman--rebase-edits)
          (push (list start stop (buffer-substring-no-properties start stop) (wingman-call-root call))
                wingman--edits)
          (when-let* ((old-edits (nthcdr 30 wingman--edits)))
            (dolist (e old-edits) (set-marker (car e) nil) (set-marker (cadr e) nil))
            (setq wingman--edits (seq-take wingman--edits 30)))
          (setq from (line-number-at-pos start) to (line-number-at-pos stop))))
      (wingman-show buffer (marker-position stop))
      (wingman-flash buffer start stop)
      (wingman-done
       call (format "Applied to %s, now lines %d-%d.  tick %d.  %s"
                    (buffer-name) from to (buffer-chars-modified-tick)
                    (cond ((eq saved t) "Saved.")
                          (saved (concat "NOT saved: " saved))
                          ((not ours) "NOT saved: the user has unsaved changes here, leave saving to them.")
                          (t "Not saved.")))))))

;;;; Noticing the user's changes to what the agent wrote

(defun wingman--edit-text (edit)
  (with-current-buffer (marker-buffer (car edit))
    (save-restriction
      (widen)
      (buffer-substring-no-properties (car edit) (cadr edit)))))

(defun wingman--rebase-edits ()
  "Accept the present state of the edits in the current buffer."
  (dolist (edit wingman--edits)
    (when (eq (marker-buffer (car edit)) (current-buffer))
      (setf (nth 2 edit) (wingman--edit-text edit)))))

(defun wingman--note-changed-edits ()
  "Report edits of the agent which the user has changed since."
  (setq wingman--edits (cl-delete-if-not (lambda (e) (marker-buffer (car e))) wingman--edits))
  (let (seen)
    (dolist (edit wingman--edits)
      (let ((text (wingman--edit-text edit))
            (buffer (marker-buffer (car edit))))
        (unless (equal text (nth 2 edit))
          (setf (nth 2 edit) text)
          (unless (memq buffer seen)
            (push buffer seen)
            (with-current-buffer buffer
              (wingman-event (nth 3 edit) "changed what you wrote in %s, near line %d; it now reads:\n%s"
                             (buffer-name) (line-number-at-pos (car edit) t)
                             (truncate-string-to-width text 1500 nil nil "…")))))))))

(add-hook 'wingman-before-reply-functions #'wingman--note-changed-edits)

(provide 'wingman-edit)
;;; wingman-edit.el ends here
