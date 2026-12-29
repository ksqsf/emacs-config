;;; wingman-context.el --- What the user is looking at  -*- lexical-binding: t; -*-

;;; Commentary:

;; The user asks from the agent's terminal, so by then "here" is no
;; longer the current buffer.  Therefore the scene is recorded whenever
;; they move from a buffer into a terminal.

;;; Code:

(require 'wingman-core)
(require 'xref)
(require 'flymake)
(require 'compile)
(require 'grep)

(defvar wingman--scene nil "The recorded scene, a plist.")
(defvar wingman--work-buffer nil "The last buffer selected which is not a terminal.")

;;;; The scene

(defun wingman--numbered (beg end)
  "Return the lines from BEG to END, with their numbers."
  (let ((n (1- (line-number-at-pos beg t))))
    (mapconcat (lambda (line) (format "%d\t%s" (cl-incf n) line))
               (split-string (buffer-substring-no-properties beg end) "\n") "\n")))

(defun wingman--capture (buffer)
  "Return the scene in BUFFER."
  (with-current-buffer buffer
    (let* ((window (get-buffer-window buffer 'visible))
           (point (if window (window-point window) (point))))
      (save-excursion
        (goto-char point)
        (list :buffer buffer :time (current-time)
              :line (line-number-at-pos nil t) :column (current-column)
              :defun (ignore-errors (add-log-current-defun))
              :region (when mark-active
                        (truncate-string-to-width
                         (buffer-substring-no-properties (min point (mark)) (max point (mark)))
                         4000 nil nil "…"))
              :visible (when window
                         (cons (line-number-at-pos (window-start window) t)
                               (line-number-at-pos (window-end window) t)))
              :text (wingman--numbered (line-beginning-position -14) (line-end-position 16))
              :diagnostics (wingman--diagnostics buffer))))))

(defun wingman--watch-windows (&optional _)
  "Record the scene when the user moves into a terminal."
  (let ((buffer (window-buffer (selected-window))))
    (cond ((minibufferp buffer))
          ((with-current-buffer buffer
             (derived-mode-p 'ghostel-mode 'vterm-mode 'eat-mode 'term-mode))
           (when (buffer-live-p wingman--work-buffer)
             (with-demoted-errors "Wingman: %S"
               (setq wingman--scene (wingman--capture wingman--work-buffer)))
             (setq wingman--work-buffer nil)))
          (t (setq wingman--work-buffer buffer)))))

(defun wingman-point-here ()
  "Record the current place as the one the next question is about."
  (interactive)
  (setq wingman--scene (wingman--capture (current-buffer))
        wingman--work-buffer nil)
  (message "The agent will take this as \"here\""))

(defun wingman--format-scene (scene root)
  "Describe SCENE to an agent working in ROOT."
  (let ((buffer (plist-get scene :buffer)))
    (cond ((not (buffer-live-p buffer)) "nothing recorded")
          ((not (wingman-allowed-p buffer root))
           "a buffer which is private or outside the project")
          (t (concat
              (format "%s line %d column %d, at %s"
                      (or (buffer-file-name buffer) (buffer-name buffer))
                      (plist-get scene :line) (plist-get scene :column)
                      (format-time-string "%T" (plist-get scene :time)))
              (when-let* ((name (plist-get scene :defun))) (format ", in %s" name))
              (pcase (plist-get scene :visible)
                (`(,from . ,to) (format ", lines %d-%d visible" from to)))
              (when-let* ((region (plist-get scene :region)))
                (format "\nSelected text:\n%s" region))
              (format "\nAround it:\n%s" (plist-get scene :text))
              (when-let* ((diagnostics (plist-get scene :diagnostics)))
                (format "\nDiagnostics:\n%s" diagnostics)))))))

(defun wingman--compilation (root)
  "Return the end of the last compilation, if it belongs to ROOT."
  (let ((buffer (or (and (boundp 'compilation-last-buffer) compilation-last-buffer)
                    (get-buffer "*compilation*"))))
    (when (and (buffer-live-p buffer) (wingman-allowed-p buffer root))
      (with-current-buffer buffer
        (save-excursion
          (goto-char (point-max))
          (forward-line -40)
          (format "%s:\n%s" (buffer-name)
                  (string-trim (buffer-substring-no-properties (point) (point-max)))))))))

(wingman-deftool "emacs_snapshot" read ()
    "Return what the user was looking at when they turned to you, the visible windows, the open project buffers and the last compilation.  Call it first when the user refers to something they see."
    (call)
  (let* ((root (wingman-call-root call)) (hidden 0)
         (allowed (lambda (b) (or (wingman-allowed-p b root) (ignore (cl-incf hidden)))))
         (buffers (cl-remove-if-not
                   (lambda (b) (and (not (string-prefix-p " " (buffer-name b))) (funcall allowed b)))
                   (buffer-list))))
    (wingman-describe call "scene")
    (wingman-done
     call
     (concat
      (format "Project: %s%s\n\n== Here ==\n%s\n\n== Visible windows ==\n%s\n\n== Buffers (* unsaved) ==\n%s\n%d others are not shown to you."
              root
              (let ((branch (let ((default-directory root))
                              (car (ignore-errors (process-lines "git" "branch" "--show-current"))))))
                (if branch (format " (branch %s)" branch) ""))
              (wingman--format-scene (or wingman--scene
                                         (and (buffer-live-p wingman--work-buffer)
                                              (wingman--capture wingman--work-buffer)))
                                     root)
              (or (cl-loop for w in (window-list nil 'no-minibuffer)
                           for b = (window-buffer w)
                           when (memq b buffers)
                           concat (format "%s line %d%s\n" (buffer-name b)
                                          (with-current-buffer b (line-number-at-pos (window-point w) t))
                                          (if (eq w (selected-window)) " (selected)" "")))
                  "")
              (mapconcat (lambda (b) (concat (if (and (buffer-file-name b) (buffer-modified-p b)) "* " "  ")
                                             (or (buffer-file-name b) (buffer-name b))))
                         (seq-take buffers 60) "\n")
              hidden)
      (when-let* ((text (wingman--compilation root)))
        (format "\n\n== Last compilation ==\n%s" text))))))

;;;; Diagnostics

(defun wingman--diagnostics (buffer)
  "Return the Flymake or Flycheck diagnostics of BUFFER as text, or nil."
  (with-current-buffer buffer
    (let ((lines
           (cond
            ((bound-and-true-p flymake-mode)
             (cl-loop for d in (flymake-diagnostics)
                      when (flymake-diagnostic-beg d)
                      collect (format "%d: %s: %s"
                                      (line-number-at-pos (flymake-diagnostic-beg d) t)
                                      (string-remove-prefix ":" (format "%s" (flymake-diagnostic-type d)))
                                      (flymake-diagnostic-text d))))
            ((bound-and-true-p flycheck-mode)
             (cl-loop for e in (bound-and-true-p flycheck-current-errors)
                      collect (format "%s: %s: %s" (flycheck-error-line e)
                                      (flycheck-error-level e) (flycheck-error-message e)))))))
      (when lines (string-join (seq-take lines 50) "\n")))))

(declare-function flycheck-error-line "flycheck")
(declare-function flycheck-error-level "flycheck")
(declare-function flycheck-error-message "flycheck")

(wingman-deftool "emacs_diagnostics" read
    ((buffer string "Buffer or file name; without it, all open project buffers and the last compilation" :optional))
    "Return the problems found by Flymake or Flycheck.  Checks the present text first, saved or not."
    (call)
  (if-let* ((name (wingman-arg call 'buffer)))
      (let ((buffer (wingman-resolve call name)))
        (wingman-describe call (buffer-name buffer) buffer)
        (with-current-buffer buffer
          (when (bound-and-true-p flymake-mode) (flymake-start)))
        (wingman-later call 0.5 #'wingman--await-diagnostics call buffer 20))
    (let ((root (wingman-call-root call)))
      (wingman-describe call "all buffers")
      (wingman-done
       call (concat
             (or (cl-loop for b in (buffer-list)
                          for text = (and (buffer-file-name b) (wingman-allowed-p b root)
                                          (wingman--diagnostics b))
                          when text concat (format "%s\n%s\n" (buffer-file-name b) text))
                 "No diagnostics in open buffers.")
             (when-let* ((text (wingman--compilation root))) (concat "\n" text)))))))

(defun wingman--await-diagnostics (call buffer tries)
  "Answer CALL with the diagnostics of BUFFER once its checkers are done."
  (with-current-buffer buffer
    (let ((busy (and (bound-and-true-p flymake-mode)
                     (cl-set-difference (flymake-running-backends) (flymake-reporting-backends)))))
      (if (and busy (> tries 0))
          (wingman-later call 0.3 #'wingman--await-diagnostics call buffer (1- tries))
        (wingman-done
         call (cond ((wingman--diagnostics buffer))
                    ((not (or (bound-and-true-p flymake-mode) (bound-and-true-p flycheck-mode)))
                     "No checker is active in this buffer; run the compiler or the tests instead.")
                    (busy "The checkers have not finished yet.")
                    (t "No problems.")))))))

;;;; Search

(defun wingman--show-results (call title lines command)
  "Show LINES, in the format of grep, and answer CALL with them.
COMMAND is what the user would use to get the same."
  (let* ((root (wingman-call-root call)) (count (length lines))
         (lines (seq-take lines 200)) (hint (wingman-hint command)))
    (with-current-buffer (get-buffer-create "*wingman-search*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (setq default-directory root)
        (insert title "\nYourself: " hint "\n\n" (string-join lines "\n") "\n"))
      (unless (derived-mode-p 'grep-mode) (grep-mode))
      (setq-local next-error-last-buffer (current-buffer))
      (goto-char (point-min))
      (wingman-describe call title (current-buffer))
      (setf (wingman-entry-output (wingman-call-entry call)) (buffer-string))
      (wingman-show (current-buffer) (point-min)))
    (wingman--narrate call hint)
    (wingman-done call (if lines
                           (concat (format "%d results%s\n" count (if (> count 200) ", the first 200" ""))
                                   (mapconcat (lambda (l) (truncate-string-to-width l 300 nil nil "…")) lines "\n"))
                         "No results."))))

(defun wingman--grep (call pattern directory)
  "Search DIRECTORY for the regexp PATTERN, and answer CALL."
  (let* ((root (wingman-call-root call))
         (default-directory root)
         (where (file-relative-name directory root))
         (buffer (generate-new-buffer " *wingman-grep*"))
         process)
    (setq process
          (make-process
           :name "wingman-grep" :buffer buffer :noquery t :connection-type 'pipe
           :command (if (executable-find "rg")
                        (list "rg" "-nH" "--no-heading" "--color=never" "--sort=path" "-e" pattern "--" where)
                      (list "grep" "-rnHIE" "--exclude-dir=.git" "-e" pattern "--" where))
           :sentinel
           (lambda (process _)
             (unless (process-live-p process)
               (let ((text (with-current-buffer buffer (buffer-string))))
                 (kill-buffer buffer)
                 (unless (wingman-call-done call)
                   (wingman-guard call
                     (if (> (process-exit-status process) 1)
                         (wingman-fail call (string-trim text))
                       (wingman--show-results
                        call (format "grep %s in %s" pattern where)
                        (cl-loop for raw in (split-string text "\n" t)
                                 for line = (string-remove-prefix "./" raw)
                                 when (and (string-match "\\`\\(.*?\\):[0-9]+:" line)
                                           ;; A sentinel runs in any directory.
                                           (wingman--file-allowed-p
                                            (expand-file-name (match-string 1 line) root) root))
                                 collect line)
                        'project-find-regexp)))))))))
    (setf (wingman-call-cancel call)
          (lambda () (when (process-live-p process) (delete-process process))))))

(defun wingman--xref-line (item root)
  "Format the xref ITEM like grep does, or return nil if it is private."
  (let* ((marker (xref-location-marker (xref-item-location item)))
         (buffer (marker-buffer marker))
         (file (buffer-file-name buffer)))
    (when (and file (not (string-match-p wingman-private-file-regexp file)))
      (with-current-buffer buffer
        (save-excursion
          (save-restriction
            (widen)
            (goto-char marker)
            (format "%s:%d:%s"
                    (if (file-in-directory-p file root) (file-relative-name file root) file)
                    (line-number-at-pos)
                    (buffer-substring-no-properties (pos-bol) (pos-eol)))))))))

(defun wingman--xref (call kind symbol buffer line)
  "Find SYMBOL, which occurs on LINE of BUFFER, through xref."
  (with-current-buffer buffer
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (forward-line (1- line))
        (unless (search-forward symbol (pos-eol) t)
          (error "`%s' is not on line %d of %s" symbol line (buffer-name)))
        (goto-char (match-beginning 0))
        (wingman-show buffer (point))
        (let* ((backend (or (xref-find-backend) (error "No xref backend")))
               (id (or (xref-backend-identifier-at-point backend) symbol))
               (items (if (equal kind "definitions")
                          (xref-backend-definitions backend id)
                        (xref-backend-references backend id))))
          (wingman--show-results
           call (format "%s of %s" kind symbol)
           (delq nil (mapcar (lambda (item) (wingman--xref-line item (wingman-call-root call))) items))
           (if (equal kind "definitions") 'xref-find-definitions 'xref-find-references)))))))

(wingman-deftool "emacs_search" read
    ((kind string "`grep', `definitions' or `references'")
     (query string "A regexp for grep, else the symbol")
     (buffer string "For definitions and references: a buffer or file where the symbol occurs" :optional)
     (line integer "For definitions and references: the line where it occurs" :optional)
     (directory string "For grep: file or directory to search, default the whole project" :optional))
    "Search the project.  Prefer definitions and references for symbols, they use the language server.  The user sees the results and how to get them."
    (call)
  (let ((kind (wingman-arg call 'kind)) (query (wingman-arg call 'query))
        (root (wingman-call-root call)))
    (pcase kind
      ("grep"
       (let ((directory (expand-file-name (wingman-arg call 'directory ".") root)))
         (unless (wingman--file-allowed-p directory root)
           (error "%s is private or outside the project" directory))
         (wingman--grep call query directory)))
      ((or "definitions" "references")
       (unless (and (wingman-arg call 'buffer) (wingman-arg call 'line))
         (error "%s need `buffer' and `line'" kind))
       (wingman--xref call kind query (wingman-resolve call (wingman-arg call 'buffer))
                      (wingman-arg call 'line)))
      (_ (error "Unknown kind %s" kind)))))

(provide 'wingman-context)
;;; wingman-context.el ends here
