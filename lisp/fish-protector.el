;;; fish-protector.el --- Protect your fish     -*- lexical-binding: t; -*-

;; THIS FILE IS A WORK IN PROGRESS.

(require 'cl-lib)

;; 魚之護衛者 Fish Protector tries to protect your fish by monitoring
;; your use of non-focus buffers.

(defvar fp-alist nil)

(defvar fp--timer nil)
(defvar fp--timetable (make-hash-table))
(defvar fp--callbacks (make-hash-table))

;;;###autoload
(defun fp-start ()
  (interactive)
  (unless fp--timer
    (setq fp--timer (run-with-timer nil 1 'fp--tick))))

;;;###autoload
(defun fp-stop ()
  (interactive)
  (cancel-timer fp--timer)
  (setq fp--timer nil))

;;;###autoload
(defun fp-reset ()
  (interactive)
  (clrhash fp--timetable)
  (when fp--timer
    (fp-stop)
    (fp-start)))

;;;###autoload
(defun fp-show-stats ()
  (interactive)
  (with-current-buffer (get-buffer-create "*fish-protector*")
    (erase-buffer)
    (maphash (lambda (group time)
               (insert (format "%s\t%d\n" group time)))
             fp--timetable)
    (pop-to-buffer (current-buffer))))

(defgroup fish-protector nil
  "Protect your fish."
  :group 'convenience)

(defcustom fp-alert-duration 8
  "Seconds for which an alert is shown."
  :type 'number)

(defcustom fp-alert-repeat-interval 300
  "Seconds before the same alert is shown again.
Limits are checked every second, so without this, an alert would be
shown as soon as it went away."
  :type 'number)

(defface fp-alert
  '((((background dark)) :background "#3a2f12" :foreground "#f2d27a")
    (t :background "#fff1c7" :foreground "#5a4300"))
  "Face for alerts.")

(defvar fp--alert-frame nil
  "The child frame that shows alerts.")
(defvar fp--alert-timer nil
  "Timer that hides the alert.")
(defvar fp--alert-times (make-hash-table :test #'equal)
  "When each message was last shown.")

(defun fp-alert (message)
  "Show MESSAGE in a banner at the top right of the selected frame.
The banner goes away by itself after `fp-alert-duration' seconds, or
with `fp-dismiss'.  Where child frames are not supported, show MESSAGE
in the echo area.  Every alert is also logged in the buffer
*fish-protector-alert*."
  (let ((last (gethash message fp--alert-times)))
    (unless (and last (< (- (float-time) last) fp-alert-repeat-interval))
      (puthash message (float-time) fp--alert-times)
      (fp--log message)
      (if (fp--child-frames-p)
          (fp--show-banner message)
        (message "%s" message)))))

(defun fp-dismiss ()
  "Hide the alert."
  (interactive)
  (when (timerp fp--alert-timer)
    (cancel-timer fp--alert-timer))
  (setq fp--alert-timer nil)
  (when (frame-live-p fp--alert-frame)
    (make-frame-invisible fp--alert-frame t)))

(defun fp--log (message)
  "Add MESSAGE to the log of alerts."
  (with-current-buffer (get-buffer-create "*fish-protector-alert*")
    (save-excursion
      (goto-char (point-max))
      (insert (format-time-string "%F %T  ") message "\n"))))

(defun fp--child-frames-p ()
  "Return non-nil if the selected frame can have child frames."
  (or (display-graphic-p)
      (featurep 'tty-child-frames)))

(defun fp--banner-text (message)
  "Return the lines of the banner for MESSAGE, and its width."
  (let* ((lines (mapcar (lambda (line) (concat " " line " "))
                        (split-string (concat "🐟 " message) "\n")))
         (width (apply #'max (mapcar #'string-width lines))))
    (cons (mapconcat (lambda (line) (string-pad line width)) lines "\n")
          width)))

(defun fp--show-banner (message)
  "Show MESSAGE in the child frame of the selected frame."
  (let* ((parent (frame-root-frame (selected-frame)))
         (buffer (get-buffer-create " *fish-protector-banner*"))
         (text (fp--banner-text message))
         (width (cdr text))
         (height (1+ (cl-count ?\n (car text)))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (car text)))
      (setq-local mode-line-format nil
                  header-line-format nil
                  tab-line-format nil
                  cursor-type nil
                  cursor-in-non-selected-windows nil
                  truncate-lines t
                  show-trailing-whitespace nil)
      (face-remap-set-base 'default 'fp-alert))
    (unless (and (frame-live-p fp--alert-frame)
                 (eq (frame-parent fp--alert-frame) parent))
      (when (frame-live-p fp--alert-frame)
        (delete-frame fp--alert-frame))
      (setq fp--alert-frame (fp--make-frame parent buffer)))
    (let ((frame fp--alert-frame))
      ;; A terminal keeps the last column for the truncation glyph.
      (set-frame-size frame (if (display-graphic-p frame) width (1+ width))
                      height)
      (set-frame-position
       frame
       (max 0 (- (frame-pixel-width parent) (frame-pixel-width frame)
                 (* 2 (frame-char-width parent))))
       (frame-char-height parent))
      (make-frame-visible frame))
    (when (timerp fp--alert-timer)
      (cancel-timer fp--alert-timer))
    (setq fp--alert-timer (run-with-timer fp-alert-duration nil #'fp-dismiss))))

(defun fp--make-frame (parent buffer)
  "Return a new invisible child frame of PARENT that shows BUFFER."
  (let* ((after-make-frame-functions nil)
         (border (if (display-graphic-p parent) 1 0))
         (frame (make-frame
                 `((parent-frame . ,parent)
                   (child-frame-border-width . ,border)
                   (internal-border-width . ,border)
                   (minibuffer . nil)
                   (visibility . nil)
                   (no-accept-focus . t)
                   (no-focus-on-map . t)
                   (no-other-frame . t)
                   (skip-taskbar . t)
                   (undecorated . t)
                   (unsplittable . t)
                   (desktop-dont-save . t)
                   (no-special-glyphs . t)
                   (left-fringe . 0)
                   (right-fringe . 0)
                   (menu-bar-lines . 0)
                   (tool-bar-lines . 0)
                   (tab-bar-lines . 0)
                   (vertical-scroll-bars . nil)
                   (horizontal-scroll-bars . nil)
                   (width . 10)
                   (height . 1))))
         (window (frame-root-window frame)))
    (set-window-buffer window buffer)
    (set-window-dedicated-p window t)
    frame))

(defun fp-add-reach-limit (group limit-secs callback)
  (cl-assert (and (symbolp group)
                  (integerp limit-secs)))
  (puthash group (cons limit-secs callback) fp--callbacks))

(defun fp-remove-limit-callback (group)
  (remhash group fp--callbacks))

(defun fp--tick ()
  (when (selected-frame)
    (let ((buf-group (catch 'found
                       (dolist (rule fp-alist)
                         (when (fp--group-rule-match-p (cdr rule) (current-buffer))
                           (throw 'found (car rule)))))))
      (when buf-group
        (let* ((old (gethash buf-group fp--timetable 0))
               (new (1+ old)))
          (puthash buf-group new fp--timetable)
          (let* ((limit/cb (gethash buf-group fp--callbacks (cons most-positive-fixnum 'ignore)))
                 (limit (car limit/cb))
                 (cb (cdr limit/cb)))
            (when (> new limit)
              (funcall cb new))))))))

;; Test this file: (fp--group-rule-match-p '(project ".emacs.d"))

(defun fp--group-rule-match-p (rule &optional buffer)
  (setq buffer (or buffer (current-buffer)))
  (pcase-exhaustive rule
    ;; Always match
    ('t t)
    ('nil nil)

    ;; (and rules...)
    (`(and . ,rules)
     (catch 'foo
       (dolist (rule rules)
         (unless (fp--group-rule-match-p rule buffer)
           (throw 'foo nil)))
       t))

    ;; (or rules...)
    (`(or . ,rules)
     (catch 'foo
       (dolist (rule rules)
         (when (fp--group-rule-match-p rule buffer)
           (throw 'foo t)))
       nil))

    ;; Major modes
    ((or `(mode ,mode)
         `(major ,mode)
         `(major-mode ,mode))
     (derived-mode-p mode))

    ;; Minor modes
    ((or `(minor ,mode)
         `(minor-mode ,mode))
     (and (boundp mode)
          (eval mode)))

    ;; File names
    ((pred stringp)
     (and buffer-file-name
          (string-match rule buffer-file-name)))
    ((or `(file ,regexp)
         `(path ,regexp))
     (and buffer-file-name
          (string-match regexp buffer-file-name)))

    ;; Projects
    (`(project ,regexp)
     (and buffer-file-name
          (let* ((proj (project-current))
                 (root (and proj (project-root proj))))
            (if root
                (string-match regexp root)
              nil))))

    ;; Arbitrary predicates
    (`(pred ,p)
     (funcall p buffer))))

(provide 'fish-protector)
;;; fish-protector.el ends here
;; Local Variables:
;; read-symbol-shorthands: (("fp-" . "fish-protector-"))
;; End:
