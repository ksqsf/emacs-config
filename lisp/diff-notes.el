;;; diff-notes.el --- Write notes on diffs, for coding agents  -*- lexical-binding: t; -*-

;;; Commentary:

;; Review changes in Magit or in the diffs of VC, and tell a coding agent what to do about them:
;;
;;   ;      write a note on the line, the lines of the region, or the file
;;          at point; change it if there is one, or delete it if left empty
;;   M-;    list all notes of this repository, to change or delete them
;;   C-c ;  paste all notes of this repository into a running agent
;;
;; Notes are written in a small window; C-c C-c saves, C-c C-k cancels.
;; They belong to the repository, so those from Magit are in VC's diffs, too.
;; In a diff that can be edited, such as a patch file, `;' inserts itself.
;;
;; The notes are pasted, not submitted, so that you can add something.
;; With a prefix argument, they are only copied.  Agents are found in
;; `agent-shell' and in terminals of `ghostel'.  Notes are kept in
;; `diff-notes-save-file' until they are sent.

;;; Code:

(require 'cl-lib)
(require 'diff-mode)
(require 'eieio)
(require 'vc)

(defvar magit-buffer-diff-range)
(defvar magit-buffer-diff-typearg)
(defvar magit-buffer-revision)
(defvar magit-diff-section-map)
(defvar magit-mode-map)
(defvar magit-root-section)
(declare-function magit-file-section-p "magit-diff" (object))
(declare-function magit-hunk-section-p "magit-diff" (object))
(declare-function magit-rev-parse "magit-git" (&rest args))
(declare-function magit-section-match "magit-section" (condition &optional section))

(declare-function agent-shell-buffers "agent-shell" ())
(declare-function agent-shell-insert "agent-shell" (&rest args))
(declare-function ghostel-paste-string "ghostel" (string))
(declare-function lifestream-terminal--agent "lifestream-terminal" (attributes))
(declare-function lifestream-terminal--foreground-process "lifestream-terminal" ())

(defface diff-notes-note '((t :inherit (italic font-lock-string-face)))
  "Face for notes in diffs."
  :group 'diff-mode)

(cl-defstruct (diff-notes-note (:constructor diff-notes--make) (:copier nil))
  "A note.  LINE is the first of the lines CODE, or nil for the whole FILE.
It is a line of the old version if OLD is non-nil.  SOURCE describes
what the diff is of.  MORE are notes without text, for selected lines in
other hunks or files."
  file line old code source text more)

(defvar diff-notes--all nil
  "Alist from repositories to their notes.")

;;;; Saving

(defcustom diff-notes-save-file (locate-user-emacs-file "diff-notes.eld")
  "File in which notes are kept until they are sent."
  :type 'file :group 'diff-mode)

(defvar diff-notes--loaded nil
  "Whether the saved notes were loaded.")

(defun diff-notes--load ()
  "Load the saved notes, once."
  (unless diff-notes--loaded
    (when (file-exists-p diff-notes-save-file)
      (condition-case err
          (let ((saved (with-temp-buffer
                         (insert-file-contents diff-notes-save-file)
                         (read (current-buffer)))))
            (unless (and (listp saved)
                         (cl-every (lambda (entry)
                                     (and (stringp (car-safe entry))
                                          (cl-every #'diff-notes-note-p (cdr entry))))
                                   saved))
              (error "Not a list of notes"))
            (pcase-dolist (`(,root . ,notes) saved)
              (setf (alist-get root diff-notes--all nil nil #'equal)
                    (append notes (alist-get root diff-notes--all nil nil #'equal)))))
        ;; Keep the file, as it would be overwritten.
        (error (let ((backup (concat diff-notes-save-file ".bad")))
                 (rename-file diff-notes-save-file backup t)
                 (display-warning 'diff-notes
                                  (format "Cannot read the saved notes (%s); they are now in %s"
                                          (error-message-string err) backup))))))
    (setq diff-notes--loaded t)))

(defun diff-notes--save ()
  "Save all notes."
  (let ((print-length nil) (print-level nil) (print-circle nil)
        (coding-system-for-write 'utf-8-emacs-unix)
        (temp (concat diff-notes-save-file ".tmp")))
    (make-directory (file-name-directory diff-notes-save-file) t)
    ;; Notes quote code, which may be private.
    (with-file-modes #o600
      (with-temp-buffer
        (insert ";; -*- mode: lisp-data; coding: utf-8-emacs -*-\n")
        (prin1 diff-notes--all (current-buffer))
        (insert "\n")
        (write-region nil nil temp nil 'silent)))
    (rename-file temp diff-notes-save-file t)))

;;;; Repositories

(defun diff-notes--root ()
  "Return the root of this repository, or this directory if there is none."
  (let ((backend (vc-responsible-backend default-directory t)))
    (file-name-as-directory
     (expand-file-name (or (and backend
                                (ignore-errors
                                  (vc-call-backend backend 'root default-directory)))
                           default-directory)))))

(defun diff-notes--notes ()
  "Return the notes of this repository."
  (diff-notes--load)
  (alist-get (diff-notes--root) diff-notes--all nil nil #'equal))

(defun diff-notes--set (notes)
  "Set the notes of this repository to NOTES, save them, and show them."
  (diff-notes--load)
  (setf (alist-get (diff-notes--root) diff-notes--all nil 'remove #'equal) notes)
  (diff-notes--save)
  (let ((root (diff-notes--root)))
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and (derived-mode-p 'magit-mode 'diff-mode 'diff-notes-list-mode)
                   (equal (diff-notes--root) root))
          (if (derived-mode-p 'diff-notes-list-mode)
              (diff-notes--list-fill)
            (diff-notes-show)))))))

;;;; Places

(cl-defstruct (diff-notes-file (:constructor diff-notes--make-file) (:copier nil))
  "The diff of the file NAME, from START to END in a buffer, with its HUNKS."
  name start end hunks)

(cl-defstruct (diff-notes-hunk (:constructor diff-notes--make-hunk) (:copier nil))
  "A hunk from START to END.  Its lines begin at CONTENT."
  start content end)

(defconst diff-notes--ranges "@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? \\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@"
  "Regexp for the heading of a hunk.")

(defun diff-notes--files (&optional visible)
  "Return the files whose diffs are in this buffer.
If VISIBLE is non-nil, leave out what is folded."
  (cond ((derived-mode-p 'diff-mode) (diff-notes--diff-files visible))
        ((bound-and-true-p magit-root-section)
         (diff-notes--magit-files magit-root-section visible))))

(defun diff-notes--magit-files (section visible)
  "Return the files in the Magit SECTION.
If VISIBLE is non-nil, leave out what is folded."
  (cond
   ((and visible (oref section hidden)) nil)
   ((magit-file-section-p section)
    (list (diff-notes--make-file
           :name (oref section value) :start (oref section start) :end (oref section end)
           :hunks (cl-loop for hunk in (oref section children)
                           when (and (magit-hunk-section-p hunk)
                                     (not (and visible (oref hunk hidden))))
                           collect (diff-notes--make-hunk
                                    :start (oref hunk start) :content (oref hunk content)
                                    :end (oref hunk end))))))
   (t (mapcan (lambda (child) (diff-notes--magit-files child visible))
              (oref section children)))))

(defun diff-notes--diff-files (visible)
  "Return the files in this buffer of `diff-mode'.
If VISIBLE is non-nil, leave out what is folded."
  (save-excursion
    (goto-char (point-min))
    (let ((root (diff-notes--root)) start old new files)
      (while (not (eobp))
        (cond
         ;; All headings before the hunks belong to the file.
         ((looking-at "\\(?:diff \\|Index: \\)")
          (unless start (setq start (point)))
          (forward-line))
         ((looking-at "--- \\([^\t\n]+\\)")
          (unless start (setq start (point)))
          (setq old (match-string-no-properties 1))
          (forward-line))
         ((and old (looking-at "\\+\\+\\+ \\([^\t\n]+\\)"))
          (setq new (match-string-no-properties 1))
          (push (diff-notes--make-file :name (diff-notes--file-name old new root)
                                       :start start)
                files)
          (setq start nil old nil)
          (forward-line)
          (setf (diff-notes-file-end (car files)) (point)))
         ((and files (looking-at diff-notes--ranges))
          (let* ((beg (point))
                 (hunk (diff-notes--make-hunk :start beg :content (pos-bol 2)
                                              :end (diff-notes--hunk-end))))
            (goto-char (diff-notes-hunk-end hunk))
            (setf (diff-notes-file-end (car files)) (point))
            (unless (and visible (invisible-p (diff-notes-hunk-content hunk)))
              (push hunk (diff-notes-file-hunks (car files))))))
         (t (forward-line))))
      (dolist (file files)
        (setf (diff-notes-file-hunks file) (nreverse (diff-notes-file-hunks file))))
      (nreverse files))))

(defun diff-notes--hunk-end ()
  "Return the end of the hunk whose heading was just matched.
Count its lines, as a removed line can look like the heading of a file."
  (let ((old (string-to-number (or (match-string 2) "1")))
        (new (string-to-number (or (match-string 4) "1"))))
    (save-excursion
      (forward-line)
      (while (and (not (eobp))
                  (or (> old 0) (> new 0) (eq (char-after) ?\\)))
        (pcase (char-after)
          (?- (cl-decf old))
          (?+ (cl-decf new))
          (?\\ nil)
          (_ (cl-decf old) (cl-decf new)))
        (forward-line))
      (point))))

(defun diff-notes--file-name (old new root)
  "Return the name of a file relative to ROOT.
OLD and NEW are its names in the diff."
  (let* ((null "/dev/null")
         (name (if (equal new null) old new))
         (name (if (and (string-match-p "\\`\\(?:a/\\|/dev/null\\'\\)" old)
                        (string-match-p "\\`\\(?:b/\\|/dev/null\\'\\)" new))
                   (substring name 2)
                 name)))
    (cond ((file-name-absolute-p name) (file-relative-name name root))
          ;; Some systems give names relative to the current directory.
          ((and (not (file-exists-p (expand-file-name name root)))
                (file-exists-p (expand-file-name name)))
           (file-relative-name (expand-file-name name) root))
          (t name))))

(defun diff-notes--walk (hunk function)
  "Call FUNCTION for each line of HUNK.
Point is at the line.  The arguments are its number and whether this is
a line of the old version.  Stop if it returns non-nil, and return that."
  (save-excursion
    (goto-char (diff-notes-hunk-start hunk))
    (when (looking-at diff-notes--ranges)
      (let ((old (string-to-number (match-string 1)))
            (new (string-to-number (match-string 3)))
            result)
        (forward-line)
        (while (and (not result) (< (point) (diff-notes-hunk-end hunk)))
          (pcase (char-after)
            (?- (setq result (funcall function old t)) (cl-incf old))
            (?\\ nil)
            (_ (setq result (funcall function new nil))
               (unless (eq (char-after) ?+) (cl-incf old))
               (cl-incf new)))
          (forward-line))
        result))))

(defun diff-notes--source ()
  "Describe what the diff at point is of."
  (if (derived-mode-p 'diff-mode)
      (diff-notes--vc-source)
    (cond ((magit-section-match [* unstaged]) "unstaged changes")
          ((magit-section-match [* staged]) "staged changes")
          ((derived-mode-p 'magit-revision-mode)
           (concat "commit " (magit-rev-parse "--short" magit-buffer-revision)))
          ((bound-and-true-p magit-buffer-diff-range)
           (concat "diff " magit-buffer-diff-range))
          ((member "--cached" (ensure-list (bound-and-true-p magit-buffer-diff-typearg)))
           "staged changes")
          (t "uncommitted changes"))))

(defun diff-notes--vc-source ()
  "Describe what the diff in this buffer of `diff-mode' is of."
  (pcase-let ((`(,old ,new)
               (mapcar (lambda (revision)
                         (if (and (stringp revision)
                                  (string-match-p "\\`[0-9a-f]\\{40,\\}\\'" revision))
                             (substring revision 0 10)
                           revision))
                       diff-vc-revisions)))
    (cond ((not diff-vc-backend) (concat "patch " (buffer-name)))
          ((and old new) (format "changes from %s to %s" old new))
          (new (format "changes up to %s" new))
          (old (format "changes since %s" old))
          (t "uncommitted changes"))))

(defun diff-notes--in-hunk (file hunk beg end)
  "Return a note without text for lines of HUNK of FILE, or nil.
They are from BEG to END.  If BEG is the heading, and END is in the same
line, take the first change."
  (let ((heading (and (= beg (diff-notes-hunk-start hunk)) (<= end (1+ beg))))
        code line old)
    (diff-notes--walk
     hunk
     (lambda (number is-old)
       (when (if heading
                 (and (null code) (memq (char-after) '(?+ ?-)))
               (and (>= (point) beg) (< (point) end)))
         (unless code (setq line number old is-old))
         (push (buffer-substring-no-properties (point) (pos-eol)) code))
       nil))
    (when code
      (diff-notes--make :file (diff-notes-file-name file)
                        :line line :old old :code (nreverse code)
                        :source (save-excursion (goto-char (diff-notes-hunk-start hunk))
                                                (diff-notes--source))))))

(defun diff-notes--at-point ()
  "Return a note without text for the selected lines, or the line or file at point."
  (if (use-region-p)
      (let* ((beg (save-excursion (goto-char (region-beginning)) (pos-bol)))
             (end (region-end))
             (parts (cl-loop
                     for file in (diff-notes--files t)
                     nconc (cl-loop
                            for hunk in (diff-notes-file-hunks file)
                            for part = (and (< (diff-notes-hunk-start hunk) end)
                                            (> (diff-notes-hunk-end hunk) beg)
                                            ;; Not only the heading.
                                            (> end (diff-notes-hunk-content hunk))
                                            (diff-notes--in-hunk file hunk beg end))
                            when part collect part))))
        (unless parts
          (user-error "No lines of a diff are selected"))
        (setf (diff-notes-note-more (car parts)) (cdr parts))
        (car parts))
    (let* ((position (pos-bol))
           (file (or (cl-find-if (lambda (file)
                                   (and (<= (diff-notes-file-start file) position)
                                        (< position (diff-notes-file-end file))))
                                 (diff-notes--files))
                     (user-error "Not at a file or a hunk")))
           (hunk (cl-find-if (lambda (hunk)
                               (and (<= (diff-notes-hunk-start hunk) position)
                                    (< position (diff-notes-hunk-end hunk))))
                             (diff-notes-file-hunks file))))
      (if hunk
          (or (diff-notes--in-hunk file hunk position (1+ position))
              (user-error "No line to write a note on"))
        (diff-notes--make :file (diff-notes-file-name file)
                          :source (diff-notes--source))))))

(defun diff-notes--parts (note)
  "Return NOTE and the notes for its other lines."
  (cons note (diff-notes-note-more note)))

(defun diff-notes--count (note)
  "Return the number of lines that NOTE is for."
  (apply #'+ (mapcar (lambda (part) (length (diff-notes-note-code part)))
                     (diff-notes--parts note))))

(defun diff-notes--same-p (a b)
  "Return non-nil if the notes A and B are at the same place."
  (and (= (diff-notes--count a) (diff-notes--count b))
       (equal (diff-notes-note-file a) (diff-notes-note-file b))
       (equal (diff-notes-note-line a) (diff-notes-note-line b))
       (eq (diff-notes-note-old a) (diff-notes-note-old b))
       (equal (car (diff-notes-note-code a)) (car (diff-notes-note-code b)))))

;;;; Showing

(defun diff-notes-show ()
  "Show the notes of this repository below their lines."
  (remove-overlays (point-min) (point-max) 'diff-notes t)
  (when-let* ((notes (diff-notes--notes))
              (files (diff-notes--files)))
    (dolist (note notes)
      (let ((parts (diff-notes--parts note)))
        (dolist (part parts)
          (dolist (file files)
            (when (equal (diff-notes-note-file part) (diff-notes-file-name file))
              (diff-notes--show-in file part note
                                   ;; The text is below the last lines.
                                   (eq part (car (last parts))))))))
      (diff-notes--bracket note))))

(defun diff-notes--show-in (file part note last)
  "Show PART of NOTE in the diff of FILE.
Show the text of NOTE if LAST is non-nil."
  (if (null (diff-notes-note-line part))
      (diff-notes--overlay (diff-notes-file-start file) part note last)
    (seq-some (lambda (hunk)
                (diff-notes--walk
                 hunk
                 (lambda (line old)
                   (when (and (eql line (diff-notes-note-line part))
                              (eq old (diff-notes-note-old part))
                              (equal (car (diff-notes-note-code part))
                                     (buffer-substring-no-properties (point) (pos-eol))))
                     (diff-notes--overlay (point) part note last)
                     t))))
              (diff-notes-file-hunks file))))

(defun diff-notes--number-width ()
  "Return the width of the line numbers that are shown in Magit."
  (if (derived-mode-p 'magit-mode) 6 0))

(defun diff-notes--overlay (position part note last)
  "Mark the lines of PART of NOTE, the first of which is at POSITION.
Show the text of NOTE below them if LAST is non-nil."
  (save-excursion
    (goto-char position)
    (let* ((beg (pos-bol))
           (end (progn (forward-line (max 0 (1- (length (diff-notes-note-code part)))))
                       (pos-eol)))
           (overlay (make-overlay beg end)))
      (overlay-put overlay 'diff-notes t)
      (overlay-put overlay 'diff-notes-note note)
      (overlay-put overlay 'evaporate t)
      (when last
        (overlay-put overlay 'after-string
                     (let ((indent (make-string (1+ (diff-notes--number-width)) ?\s)))
                       (propertize (concat "\n" indent "✎ "
                                           (string-replace "\n" (concat "\n  " indent)
                                                           (diff-notes-note-text note)))
                                   'face 'diff-notes-note)))))))

(defun diff-notes--bracket (note)
  "Draw a bracket at the right of the lines of NOTE, if they are several."
  (let ((overlays (cl-remove-if-not
                   (lambda (overlay) (eq note (overlay-get overlay 'diff-notes-note)))
                   (overlays-in (point-min) (point-max))))
        lines)
    (when overlays
      (save-excursion
        (goto-char (apply #'min (mapcar #'overlay-start overlays)))
        (let ((end (apply #'max (mapcar #'overlay-end overlays))))
          (while (< (point) end)
            (unless (invisible-p (point))
              (push (point) lines))
            (forward-line)))
        (setq lines (nreverse lines))
        (when (cdr lines)
          (let* ((widths (mapcar (lambda (line)
                                   (goto-char line)
                                   (+ (diff-notes--number-width)
                                      (string-width (buffer-substring-no-properties
                                                     line (pos-eol)))))
                                 lines))
                 (column (+ 2 (apply #'max widths)))
                 (window (get-buffer-window nil t))
                 ;; It must be visible if some lines are long.
                 (column (if window (min column (- (window-body-width window) 14)) column)))
            (cl-loop
             for (line . more) on lines
             for first = t then nil
             do (goto-char line)
             (let ((string (concat (propertize " " 'display `(space :align-to ,column))
                                   (propertize (cond (first "╮") (more "│")
                                                     (t (format "╯ %d lines" (diff-notes--count note))))
                                               'face 'diff-notes-note)))
                   (shown (and (null more)
                               (cl-find-if (lambda (overlay)
                                             (and (overlay-get overlay 'after-string)
                                                  (= (overlay-end overlay) (pos-eol))))
                                           overlays))))
               (if shown
                   ;; Before the text of the note.
                   (overlay-put shown 'after-string
                                (concat string (overlay-get shown 'after-string)))
                 (let ((overlay (make-overlay line (pos-eol))))
                   (overlay-put overlay 'diff-notes t)
                   (overlay-put overlay 'evaporate t)
                   (overlay-put overlay 'after-string string)))))))))))

(defun diff-notes--shown-at-point ()
  "Return the note that covers the line at point, or nil."
  (cl-some (lambda (overlay) (overlay-get overlay 'diff-notes-note))
           (overlays-in (pos-bol) (1+ (pos-bol)))))

;;;; Sending

(defun diff-notes--sort (notes)
  "Return NOTES sorted by file and line."
  (sort (copy-sequence notes)
        (lambda (a b)
          (let ((x (diff-notes-note-file a)) (y (diff-notes-note-file b)))
            (if (equal x y)
                (< (or (diff-notes-note-line a) 0) (or (diff-notes-note-line b) 0))
              (string< x y))))))

(defun diff-notes--prompt (notes)
  "Return a prompt with NOTES."
  (let ((notes (diff-notes--sort notes))
        (number 0))
    (concat
     "Please address these review notes on the diff:\n\n"
     (mapconcat
      (lambda (note)
        (concat (format "%d. " (cl-incf number))
                (mapconcat
                 (lambda (part)
                   (concat (format "%s (%s%s)\n" (diff-notes--place part)
                                   (diff-notes-note-source part)
                                   (if (diff-notes-note-old part)
                                       ", line number before the change" ""))
                           (mapconcat (lambda (line) (concat "   > " line "\n"))
                                      (diff-notes-note-code part) "")))
                 (diff-notes--parts note) "   ")
                "   " (string-replace "\n" "\n   " (diff-notes-note-text note)) "\n"))
      notes "\n"))))

(defun diff-notes--agents ()
  "Return an alist of buffers with agents, and their descriptions.
Those that run in this repository come first."
  (let ((root (diff-notes--root))
        (shells (and (featurep 'agent-shell) (agent-shell-buffers)))
        here other)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when-let* ((agent (cond ((memq buffer shells) "agent-shell")
                                 ((and (derived-mode-p 'ghostel-mode)
                                       (require 'lifestream-terminal nil t))
                                  (when-let* ((pid (lifestream-terminal--foreground-process)))
                                    (lifestream-terminal--agent (process-attributes pid)))))))
          (if (file-in-directory-p default-directory root)
              (push (cons (format "%s (%s)" (buffer-name) agent) buffer) here)
            (push (cons (format "%s (%s, elsewhere)" (buffer-name) agent) buffer) other)))))
    (cons (length here) (nconc (nreverse here) (nreverse other)))))

(defun diff-notes--choose-agent ()
  "Return the buffer of an agent, or nil if there is none."
  (pcase-let ((`(,here . ,agents) (diff-notes--agents)))
    (cond ((null agents) nil)
          ((= here 1) (cdar agents))
          (t (cdr (assoc (completing-read "Send notes to: " agents nil t) agents))))))

;;;; Commands

;;;###autoload
(defun diff-notes-edit ()
  "Write a note on the line, the lines of the region, or the file at point.
If there is a note already, change it."
  (interactive)
  (let* ((region (use-region-p))
         (new (and (or region (not (diff-notes--shown-at-point)))
                   (diff-notes--at-point))))
    (deactivate-mark)
    (diff-notes--compose
     (or (and (not region) (diff-notes--shown-at-point))
         (cl-find new (diff-notes--notes) :test #'diff-notes--same-p)
         new))))

;;;###autoload
(defun diff-notes-send (&optional copy)
  "Paste the notes of this repository into a running agent, without submitting.
Delete them then.  If COPY is non-nil, or there is no agent, only copy
them.  They are always copied, too."
  (interactive "P")
  (let* ((notes (or (diff-notes--notes) (user-error "No notes in this repository")))
         (prompt (diff-notes--prompt notes))
         (buffer (and (not copy) (diff-notes--choose-agent))))
    (kill-new prompt)
    (if (not buffer)
        (message "Copied %d notes%s" (length notes) (if copy "" ", as no agent is running"))
      (if (with-current-buffer buffer (derived-mode-p 'ghostel-mode))
          (with-current-buffer buffer (ghostel-paste-string prompt))
        (agent-shell-insert :text prompt :no-focus t :shell-buffer buffer))
      (diff-notes--set nil)
      (pop-to-buffer buffer)
      (message "Pasted %d notes; submit them when you are ready" (length notes)))))

;;;; Writing

(defvar-local diff-notes--current nil "The note that is written here.")

(defvar-keymap diff-notes-compose-mode-map
  "C-c C-c" #'diff-notes-save
  "C-c C-k" #'diff-notes-cancel)

(define-derived-mode diff-notes-compose-mode text-mode "Note"
  "Major mode for writing a note on a diff."
  (display-line-numbers-mode -1)
  (visual-line-mode 1)
  (setq header-line-format
        (substitute-command-keys
         " \\<diff-notes-compose-mode-map>\\[diff-notes-save] save (delete if empty) · \\[diff-notes-cancel] cancel")))

(defun diff-notes--place (note)
  "Return the file and the line of NOTE as a string."
  (concat (diff-notes-note-file note)
          (if (diff-notes-note-line note) (format ":%d" (diff-notes-note-line note)) "")))

(defun diff-notes--compose (note)
  "Write the text of NOTE in a small window below."
  (let ((root (diff-notes--root))
        (buffer (get-buffer-create (format "*note: %s*" (diff-notes--place note)))))
    (with-current-buffer buffer
      ;; If it is being written already, go on.
      (unless (eq diff-notes--current note)
        (erase-buffer)
        (diff-notes-compose-mode)
        (setq default-directory root
              diff-notes--current note)
        (setq header-line-format
              (concat (format " Note on %s" (let ((count (diff-notes--count note)))
                                              (pcase count
                                                (0 "the file")
                                                (1 "1 line")
                                                (_ (format "%d lines" count)))))
                      " ·" header-line-format))
        (insert (or (diff-notes-note-text note) ""))
        (set-buffer-modified-p nil)))
    (select-window (display-buffer buffer '((display-buffer-below-selected)
                                            (window-height . 8))))))

(defun diff-notes-save ()
  "Save the note that is written in this buffer, or delete it if it is empty."
  (interactive nil diff-notes-compose-mode)
  (let ((note diff-notes--current)
        (notes (diff-notes--notes))
        (text (string-trim (buffer-substring-no-properties (point-min) (point-max)))))
    (if (equal text "")
        (setq notes (remq note notes))
      (setf (diff-notes-note-text note) text)
      (unless (memq note notes)
        (setq notes (append notes (list note)))))
    (diff-notes--set notes)
    (quit-restore-window nil 'kill)))

(defun diff-notes-cancel ()
  "Forget what was written in this buffer."
  (interactive nil diff-notes-compose-mode)
  (set-buffer-modified-p nil)
  (quit-restore-window nil 'kill))

;;;; List

(defvar-keymap diff-notes-list-mode-map
  :parent special-mode-map
  "RET" #'diff-notes-list-visit
  "e" #'diff-notes-list-edit
  ";" #'diff-notes-list-edit
  "d" #'diff-notes-list-delete
  "k" #'diff-notes-list-delete
  "D" #'diff-notes-list-delete-all
  "n" #'diff-notes-list-next
  "p" #'diff-notes-list-previous
  "C-c ;" #'diff-notes-send)

(define-derived-mode diff-notes-list-mode special-mode "Notes"
  "Major mode for the list of notes on diffs."
  (visual-line-mode 1)
  (setq header-line-format
        " RET go to · e edit · d delete · D delete all · C-c ; send · q quit")
  (setq-local revert-buffer-function (lambda (&rest _) (diff-notes--list-fill))))

;;;###autoload
(defun diff-notes-list ()
  "List the notes of this repository."
  (interactive)
  (let ((root (diff-notes--root)))
    (pop-to-buffer (get-buffer-create
                    (format "*notes: %s*" (file-name-nondirectory (directory-file-name root)))))
    (unless (derived-mode-p 'diff-notes-list-mode)
      (diff-notes-list-mode))
    (setq default-directory root)
    (diff-notes--list-fill)))

(defun diff-notes--list-fill ()
  "Insert the notes of this repository in the current list."
  (let ((inhibit-read-only t) (line (line-number-at-pos)) file)
    (erase-buffer)
    (dolist (note (diff-notes--sort (diff-notes--notes)))
      (unless (equal file (diff-notes-note-file note))
        (insert (if file "\n" "")
                (propertize (setq file (diff-notes-note-file note))
                            'face (if (facep 'magit-section-heading) 'magit-section-heading 'bold))
                "\n"))
      (let ((start (point)))
        (insert (propertize (diff-notes--list-code note) 'face 'shadow)
                "       ✎ " (string-replace "\n" "\n         " (diff-notes-note-text note))
                "\n")
        (put-text-property start (point) 'diff-notes-note note)))
    (when (bobp)
      (insert "No notes.\n"))
    (goto-char (point-min))
    (forward-line (1- line))
    (unless (diff-notes--listed)
      (unless (ignore-errors (diff-notes-list-next) t)
        (ignore-errors (diff-notes-list-previous))))))

(defun diff-notes--list-code (note)
  "Return the first lines of NOTE with their first line number."
  (let ((code (or (mapcan (lambda (part) (copy-sequence (diff-notes-note-code part)))
                          (diff-notes--parts note))
                  (list "whole file")))
        (number (diff-notes-note-line note)))
    (concat (mapconcat (lambda (line)
                         (prog1 (format "%5s  %s\n" (or number "")
                                        (truncate-string-to-width line 70 nil nil "…"))
                           (setq number nil)))
                       (take 5 code) "")
            (if (nthcdr 5 code) "       …\n" ""))))

(defun diff-notes--listed ()
  "Return the note at point in the list, or nil."
  (get-text-property (pos-bol) 'diff-notes-note))

(defun diff-notes--listed-or-error ()
  "Return the note at point in the list."
  (or (diff-notes--listed) (user-error "No note here")))

(defun diff-notes--list-move (step)
  "Move to another note, by lines of STEP."
  (let ((start (point)) (note (diff-notes--listed)))
    (while (and (zerop (forward-line step)) (not (eobp))
                (or (null (diff-notes--listed)) (eq note (diff-notes--listed)))))
    (if (or (null (diff-notes--listed)) (eq note (diff-notes--listed)))
        (progn (goto-char start) (user-error "No more notes"))
      ;; To the first line of the note.
      (let ((found (diff-notes--listed)))
        (while (and (not (bobp))
                    (eq found (get-text-property (pos-bol 0) 'diff-notes-note)))
          (forward-line -1))))))

(defun diff-notes-list-next ()
  "Move to the next note."
  (interactive nil diff-notes-list-mode)
  (diff-notes--list-move 1))

(defun diff-notes-list-previous ()
  "Move to the previous note."
  (interactive nil diff-notes-list-mode)
  (diff-notes--list-move -1))

(defun diff-notes-list-edit ()
  "Change the note at point."
  (interactive nil diff-notes-list-mode)
  (diff-notes--compose (diff-notes--listed-or-error)))

(defun diff-notes-list-delete ()
  "Delete the note at point."
  (interactive nil diff-notes-list-mode)
  (diff-notes--set (remq (diff-notes--listed-or-error) (diff-notes--notes))))

(defun diff-notes-list-delete-all ()
  "Delete all notes of this repository."
  (interactive nil diff-notes-list-mode)
  (when (yes-or-no-p "Delete all notes of this repository? ")
    (diff-notes--set nil)))

(defun diff-notes-list-visit ()
  "Go to the note at point in a diff that shows it, or else to its file."
  (interactive nil diff-notes-list-mode)
  (let* ((note (diff-notes--listed-or-error))
         (root default-directory)
         (overlay (cl-some (lambda (buffer)
                             (with-current-buffer buffer
                               (and (derived-mode-p 'magit-mode 'diff-mode)
                                    (cl-find note (overlays-in (point-min) (point-max))
                                             :key (lambda (overlay)
                                                    (overlay-get overlay 'diff-notes-note))))))
                           (buffer-list))))
    (if overlay
        (progn (pop-to-buffer (overlay-buffer overlay))
               (goto-char (overlay-start overlay)))
      (find-file-other-window (expand-file-name (diff-notes-note-file note) root))
      (when (diff-notes-note-line note)
        (goto-char (point-min))
        (forward-line (1- (diff-notes-note-line note)))))))

(defun diff-notes--show-after (&rest _)
  "Show the notes again, after the diffs in this buffer changed."
  (when (diff-notes--notes) (diff-notes-show)))

(defvar diff-notes-mode)

(defun diff-notes--set-up-magit ()
  "Set up or remove the keys and hooks for Magit."
  (if diff-notes-mode
      (progn
        (keymap-set magit-diff-section-map ";" #'diff-notes-edit)
        (keymap-set magit-mode-map "C-c ;" #'diff-notes-send)
        (keymap-set magit-mode-map "M-;" #'diff-notes-list)
        (add-hook 'magit-refresh-buffer-hook #'diff-notes--show-after)
        ;; When a file is unfolded.
        (advice-add 'magit-section--opportunistic-wash :after #'diff-notes--show-after))
    (keymap-unset magit-diff-section-map ";" t)
    (keymap-unset magit-mode-map "C-c ;" t)
    (keymap-unset magit-mode-map "M-;" t)
    (remove-hook 'magit-refresh-buffer-hook #'diff-notes--show-after)
    (advice-remove 'magit-section--opportunistic-wash #'diff-notes--show-after)))

;;;###autoload
(define-minor-mode diff-notes-mode
  "Write notes on diffs in Magit and VC, and send them to coding agents."
  :global t :group 'diff-mode
  (if diff-notes-mode
      (progn
        (diff-notes--load)
        (keymap-set diff-mode-read-only-map ";" #'diff-notes-edit)
        ;; This map is for keys with M-, such as M-; here.
        (keymap-set diff-mode-shared-map ";" #'diff-notes-list)
        (keymap-set diff-mode-map "C-c ;" #'diff-notes-send)
        (add-hook 'diff-mode-hook #'diff-notes--show-after)
        ;; VC inserts the diff after it turned on `diff-mode'.
        (add-hook 'vc-diff-finish-functions #'diff-notes--show-after))
    (keymap-unset diff-mode-read-only-map ";" t)
    (keymap-unset diff-mode-shared-map ";" t)
    (keymap-unset diff-mode-map "C-c ;" t)
    (remove-hook 'diff-mode-hook #'diff-notes--show-after)
    (remove-hook 'vc-diff-finish-functions #'diff-notes--show-after))
  (with-eval-after-load 'magit
    (diff-notes--set-up-magit)))

(provide 'diff-notes)
;;; diff-notes.el ends here
