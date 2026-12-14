;; -*- lexical-binding: t; -*-

;; A mode line that is fast, and shows what matters at the moment.
;;
;;  1  ● emacs.d/modules/prelude-ui.el  (branch) master    ✖ 1 ▲ 2  Elisp  120:4 35%
;;
;; It is built by one function for each window.  Whatever needs a lookup
;; (the project, the branch, the icon, the number of errors) is cached in
;; the buffer until it changes.  If the window is too narrow, the least
;; important parts are left out: see `+ml-optional'.

(require 'cl-lib)
(require 'warnings)
(require 'nerd-icons)

(defgroup +ml nil "The mode line." :group 'mode-line)

(defface +ml-number '((t :inherit font-lock-keyword-face :inverse-video t :weight bold))
  "Face for the number of the selected window."
  :group '+ml)
(defface +ml-name '((t :weight bold))
  "Face for the name of the buffer in the selected window."
  :group '+ml)
(defface +ml-dim '((t :inherit shadow))
  "Face for details."
  :group '+ml)
(defface +ml-project '((t :inherit font-lock-function-name-face))
  "Face for the name of the project."
  :group '+ml)

(defvar +ml-optional
  '(flags clock flymake process minor vc agenda mode input coding dir misc)
  "Parts that may be left out, the most important first.")

(defvar flymake-mode)
(defvar vc-mode-line-map)
(defvar tramp-mode)
(defvar dape-active-mode)
(declare-function winum-get-number "winum" (&optional window))
(declare-function flymake-diagnostics "flymake" (&optional beg end))
(declare-function flymake-diagnostic-type "flymake" (diag))
(declare-function flymake--severity "flymake" (type))
(declare-function project-root "project" (project))
(declare-function project-name "project" (project))

;;;; Helpers

(defun +ml--text (string &optional face &rest properties)
  "Return STRING with FACE and PROPERTIES, or nil if it is empty."
  (unless (or (null string) (equal string ""))
    (apply #'propertize string (append (and face (list 'face face)) properties))))

(defun +ml--escape (string)
  "Return STRING such that `%' is not special in the mode line."
  (let ((start 0) position pieces)
    (while (setq position (string-search "%" string start))
      (push (substring string start (1+ position)) pieces)
      (push (substring string position (1+ position)) pieces)
      (setq start (1+ position)))
    (if pieces
        (apply #'concat (nreverse (cons (substring string start) pieces)))
      string)))

(defmacro +ml--cached (variable key &rest body)
  "Return the value of BODY, kept in buffer-local VARIABLE while KEY is the same.
KEY is compared with `equal', so strings that are `eq' are fast."
  (declare (indent 2))
  `(let ((key ,key))
     (if (and ,variable (equal (car ,variable) key))
         (cdr ,variable)
       (cdr (setq ,variable (cons key (progn ,@body)))))))

(defvar-local +ml--dir nil)
(defvar-local +ml--vc nil)
(defvar-local +ml--mode nil)
(defvar-local +ml--icon nil)
(defvar-local +ml--coding nil)
(defvar-local +ml--flymake nil)

;;;; Parts

(defun +ml--number (active)
  "Return the number of the window, emphasized if ACTIVE."
  (let ((number (and (bound-and-true-p winum-mode) (winum-get-number))))
    (if number
        (+ml--text (format " %d " number) (if active '+ml-number '+ml-dim))
      " ")))

(defun +ml--state ()
  "Return a mark for a buffer that is modified or read-only."
  (cond ((not buffer-file-name) "  ")
        ((buffer-modified-p) (+ml--text "● " 'warning 'help-echo "Modified"))
        (buffer-read-only (+ml--text "⊘ " 'error 'help-echo "Read-only"))
        (t "  ")))

(defun +ml--icon (active)
  "Return the icon of the major mode, in color if ACTIVE."
  (let ((icon (+ml--cached +ml--icon major-mode
                (let ((icon (ignore-errors (nerd-icons-icon-for-mode major-mode))))
                  (if (stringp icon) (concat icon " ") "")))))
    (if active icon (+ml--text (substring-no-properties icon) '+ml-dim))))

(defun +ml--name (active)
  "Return the name of the buffer, emphasized if ACTIVE."
  (if (local-variable-p 'mode-line-buffer-identification)
      ;; Info, Gnus and others show more than the name.
      (string-trim (format-mode-line mode-line-buffer-identification))
    (propertize (buffer-name)
                'face (if active '+ml-name '+ml-dim)
                'help-echo (or buffer-file-name default-directory)
                'mouse-face 'mode-line-highlight
                'local-map mode-line-buffer-identification-keymap)))

(defun +ml--dir ()
  "Return the project and the directory of the file, as a short prefix."
  (when buffer-file-name
    (+ml--cached +ml--dir (cons buffer-file-name default-directory)
      (if-let* ((remote (file-remote-p buffer-file-name)))
          ;; Never ask a remote host while drawing.
          (+ml--text (concat remote " ") 'font-lock-constant-face)
        (let* ((dir (file-name-directory buffer-file-name))
               (project (ignore-errors (project-current nil dir)))
               (root (and project (expand-file-name (project-root project)))))
          (if (and root (string-prefix-p root dir))
              (concat (+ml--text (ignore-errors (project-name project)) '+ml-project)
                      (+ml--text (concat "/" (+ml--shorten (substring dir (length root))))
                                 '+ml-dim))
            (+ml--text (+ml--shorten (abbreviate-file-name dir)) '+ml-dim)))))))

(defun +ml--shorten (dir)
  "Return DIR with only the last two names in full."
  (let ((names (split-string (directory-file-name dir) "/")))
    (if (equal dir "")
        ""
      (concat (mapconcat #'identity
                         (append (mapcar (lambda (name)
                                           (substring name 0 (min 1 (length name))))
                                         (butlast names 2))
                                 (last names 2))
                         "/")
              (if (equal dir "/") "" "/")))))

(defun +ml--vc ()
  "Return the branch, colored if the file has changes."
  (when (stringp vc-mode)
    (+ml--cached +ml--vc vc-mode
      (let ((text (string-trim (substring-no-properties vc-mode))))
        (when (string-match "\\`\\([[:alnum:]]+\\)\\([-:@!?+]\\)\\(.*\\)" text)
          (let ((state (match-string 2 text))
                (branch (match-string 3 text)))
            (propertize (concat "\N{U+E0A0} " (truncate-string-to-width branch 24 nil nil "…"))
                        'face (if (equal state "-") '+ml-dim 'warning)
                        'help-echo (concat text (if (equal state "-") "" " (changed)"))
                        'mouse-face 'mode-line-highlight
                        'local-map (bound-and-true-p vc-mode-line-map))))))))

(defun +ml--flymake ()
  "Return the numbers of errors, warnings and notes."
  (when (bound-and-true-p flymake-mode)
    (cdr (or +ml--flymake
             (setq +ml--flymake
                   (let ((errors 0) (warnings 0) (notes 0))
                     (dolist (diagnostic (flymake-diagnostics))
                       (let ((severity (flymake--severity
                                        (flymake-diagnostic-type diagnostic))))
                         (cond ((>= severity (warning-numeric-level :error)) (cl-incf errors))
                               ((>= severity (warning-numeric-level :warning))
                                (cl-incf warnings))
                               (t (cl-incf notes)))))
                     (cons t (+ml--counts errors warnings notes))))))))

(defvar-keymap +ml-flymake-map
  "<mode-line> <mouse-1>" #'flymake-show-buffer-diagnostics)

(defun +ml--counts (errors warnings notes)
  "Return a text for the numbers of ERRORS, WARNINGS and NOTES."
  (let ((parts (cl-loop for (count glyph face) in `((,errors "✖" error)
                                                    (,warnings "▲" warning)
                                                    (,notes "•" +ml-dim))
                        when (> count 0)
                        collect (propertize (format "%s %d" glyph count) 'face face))))
    (when parts
      (propertize (string-join parts " ")
                  'help-echo "mouse-1: show diagnostics"
                  'mouse-face 'mode-line-highlight
                  'local-map +ml-flymake-map))))

(defun +ml--forget-flymake (&rest _)
  "Count the diagnostics of this buffer again."
  (setq +ml--flymake nil))

(with-eval-after-load 'flymake
  (advice-add 'flymake--publish-diagnostics :after #'+ml--forget-flymake)
  (add-hook 'flymake-mode-hook #'+ml--forget-flymake))

(defun +ml--flags ()
  "Return what is unusual at the moment."
  (let ((depth (- (recursion-depth) (minibuffer-depth)))
        flags)
    (when (use-region-p)
      (let* ((beg (region-beginning)) (end (region-end)) (size (- end beg)))
        (push (propertize (if (< size 100000)
                              (format "%dL %dC" (count-lines beg end) size)
                            (format "%dC" size))
                          'face 'font-lock-constant-face 'help-echo "Size of the region")
              flags)))
    (when (buffer-narrowed-p)
      (push (propertize "narrowed" 'face 'warning 'help-echo "mouse-1: widen"
                        'mouse-face 'mode-line-highlight
                        'local-map (define-keymap "<mode-line> <mouse-1>" #'mode-line-widen))
            flags))
    (when defining-kbd-macro
      (push (propertize "● macro" 'face 'error) flags))
    (when (> depth 0)
      (push (propertize (format "↻%d" depth) 'face 'error
                        'help-echo "Recursive edit: C-M-c ends it")
            flags))
    (and flags (string-join flags "  "))))

(defun +ml--process ()
  "Return the status of the process or compilation of this buffer."
  (when mode-line-process
    (let ((text (string-trim (format-mode-line mode-line-process))))
      (and (not (equal text "")) text))))

(defun +ml--mode ()
  "Return the name of the major mode."
  (+ml--cached +ml--mode (cons major-mode mode-name)
    (+ml--text (if (stringp mode-name) mode-name
                 (substring-no-properties (format-mode-line mode-name)))
               '+ml-dim
               'help-echo "mouse-1: major mode menu\nmouse-3: minor modes"
               'mouse-face 'mode-line-highlight
               'local-map mode-line-major-mode-keymap)))

(defun +ml--minor ()
  "Return the indicators of minor modes, except those that are diminished."
  (let ((text (string-trim
               (format-mode-line
                ;; `+ml--flymake' shows more.
                (remq (assq 'flymake-mode minor-mode-alist) minor-mode-alist)))))
    (unless (equal text "")
      (propertize text
                  'help-echo "mouse-1: minor mode menu"
                  'mouse-face 'mode-line-highlight
                  'local-map mode-line-minor-mode-keymap))))

(defun +ml--input ()
  "Return the input method."
  (and current-input-method-title
       (+ml--text current-input-method-title 'font-lock-string-face)))

(defun +ml--coding ()
  "Return the encoding and line endings if they are unusual."
  (when buffer-file-name
    (+ml--cached +ml--coding buffer-file-coding-system
      (let* ((coding buffer-file-coding-system)
             (base (and coding (coding-system-base coding)))
             (eol (and coding (coding-system-eol-type coding))))
        (+ml--text (string-join
                    (delq nil (list (unless (memq base '(nil utf-8 utf-8-emacs prefer-utf-8
                                                             undecided us-ascii))
                                      (symbol-name base))
                                    (pcase eol (1 "CRLF") (2 "CR"))))
                    " ")
                   'warning 'help-echo "Encoding or line endings")))))

(defun +ml--misc ()
  "Return what other packages want to show."
  (let* ((global-mode-string (if (listp global-mode-string)
                                 ;; `+ml--clock' shows it.
                                 (remq 'org-mode-line-string global-mode-string)
                               global-mode-string))
         (text (string-trim (format-mode-line mode-line-misc-info))))
    (and (not (equal text "")) text)))

(defun +ml--position ()
  "Return the line, the column and how far down this is."
  (string-pad (format-mode-line "%l:%c %p" 0) 10 nil t))

;;;; Org clock and agenda

(defvar org-mode-line-string)
(defvar org-clock-heading)
(defvar org-clock-effort)
(defvar org-clock-task-overrun)
(defvar org-clock-mode-line-map)
(declare-function org-clocking-p "org-clock" ())
(declare-function org-clock-get-clocked-time "org-clock" ())
(declare-function org-duration-from-minutes "org-duration" (minutes &optional fmt canonical))
(declare-function org-agenda-files "org" (&optional unrestricted archives))
(declare-function org-agenda-file-p "org" (&optional file))
(declare-function lifestream--day-start "lifestream" (days))
(declare-function lifestream-org-agenda--future "lifestream-org-agenda" (start end))

(defvar +ml--clock nil "Text for the running clock, and what it is for.")

(defun +ml--clock ()
  "Return the time and the title of the task that is clocked in."
  (when (and (featurep 'org-clock) (org-clocking-p))
    ;; Org changes this string every minute.
    (+ml--cached +ml--clock org-mode-line-string
      (propertize
       (concat "▶ " (org-duration-from-minutes (org-clock-get-clocked-time))
               (and org-clock-effort (concat "/" org-clock-effort))
               " " (truncate-string-to-width
                    (substring-no-properties (or org-clock-heading "")) 28 nil nil "…"))
       'face (if org-clock-task-overrun 'error 'success)
       'help-echo "Clocked in\nmouse-1: clock menu\nmouse-2: go to the task"
       'mouse-face 'mode-line-highlight
       'local-map org-clock-mode-line-map))))

(defvar +ml--agenda nil
  "What is due: a text, and an alist of later times today and titles.")
(defvar +ml--agenda-time 0 "When `+ml--agenda' was computed, 0 if it is outdated.")
(defvar +ml--agenda-timer nil)

(defvar-keymap +ml-agenda-map
  "<mode-line> <mouse-1>" #'org-agenda-list)

(defun +ml--agenda ()
  "Return the number of tasks that are due, and the next appointment."
  (let* ((now (float-time))
         (next (cl-find-if (lambda (entry) (< now (car entry) (+ now 3600)))
                           (cdr +ml--agenda)))
         (texts (delq nil (list (car +ml--agenda)
                                (and next
                                     (propertize
                                      (concat (format-time-string "%H:%M " (car next))
                                              (truncate-string-to-width (cdr next) 20 nil nil "…"))
                                      'face 'warning))))))
    (when texts
      (propertize (string-join texts " ")
                  'mouse-face 'mode-line-highlight
                  'local-map +ml-agenda-map))))

(defun +ml--update-agenda ()
  "Look up what is due today, if that was some time ago.
This runs when Emacs is idle.  It does not open files: it waits until
the agenda was used once."
  (when (and (> (- (float-time) +ml--agenda-time) 300)
             (featurep 'org-agenda)
             (cl-every #'get-file-buffer (org-agenda-files nil 'ifmode))
             (require 'lifestream-org-agenda nil t))
    (setq +ml--agenda-time (float-time))
    (let ((deadlines 0) (tasks 0) later)
      (dolist (entry (with-demoted-errors "Agenda in the mode line: %S"
                       (lifestream-org-agenda--future (float-time)
                                                      (lifestream--day-start 1))))
        (set-marker (plist-get entry :id) nil)
        (let ((kind (plist-get entry :kind)))
          (cond ((and (not (plist-get entry :all-day)) (not (plist-get entry :overdue)))
                 (push (cons (plist-get entry :time) (plist-get entry :title)) later))
                ((equal kind "deadline") (cl-incf deadlines))
                ((equal kind "scheduled") (cl-incf tasks)))))
      (setq +ml--agenda
            (cons (and (> (+ deadlines tasks) 0)
                       (propertize (format "⚑ %d" (+ deadlines tasks))
                                   'face (if (> deadlines 0) 'warning '+ml-dim)
                                   'help-echo
                                   (format "Due or overdue: %d deadlines, %d scheduled\nmouse-1: agenda"
                                           deadlines tasks)))
                  (sort later (lambda (a b) (< (car a) (car b))))))
      (force-mode-line-update t))))

(defun +ml--agenda-changed ()
  "Look up the agenda again soon, if this is one of its files."
  (when (and (derived-mode-p 'org-mode) (org-agenda-file-p))
    (setq +ml--agenda-time 0)))

(add-hook 'after-save-hook #'+ml--agenda-changed)
(add-hook 'org-after-todo-state-change-hook #'+ml--agenda-changed)
(when (timerp +ml--agenda-timer)
  (cancel-timer +ml--agenda-timer))
(setq +ml--agenda-timer (run-with-idle-timer 3 t #'+ml--update-agenda))

;;;; Everything

(defun +ml-render ()
  "Return the mode line for the selected window."
  (let* ((active (mode-line-window-selected-p))
         (number (+ml--number active))
         (icon (+ml--icon active))
         (name (+ml--name active))
         (state (+ml--state))
         (position (propertize (concat (+ml--position) " ") 'face (unless active '+ml-dim)))
         (room (- (window-total-width) 2
                  (string-width number) 1 (string-width state) (string-width icon)
                  (string-width name) (string-width position)))
         parts)
    (when (< room 0)
      (setq name (truncate-string-to-width
                  name (max 6 (+ (string-width name) room)) nil nil "…")))
    (when active
      (dolist (part +ml-optional)
        (when-let* (((> room 4))
                    (text (pcase part
                            ('flymake (+ml--flymake))
                            ('flags (+ml--flags))
                            ('clock (+ml--clock))
                            ('agenda (+ml--agenda))
                            ('process (+ml--process))
                            ('vc (+ml--vc))
                            ('mode (+ml--mode))
                            ('minor (+ml--minor))
                            ('input (+ml--input))
                            ('coding (+ml--coding))
                            ('dir (+ml--dir))
                            ('misc (+ml--misc))))
                    (width (+ (string-width text) (if (eq part 'dir) 0 2)))
                    ((<= width room)))
          (push (cons part text) parts)
          (setq room (- room width)))))
    (cl-flet ((show (part) (when-let* ((text (alist-get part parts))) (concat "  " text))))
      (let ((left (concat number " " state icon (alist-get 'dir parts) name
                          (show 'vc) (show 'process) (show 'flags)))
            (right (concat (show 'misc) (show 'clock) (show 'agenda) (show 'flymake) (show 'input) (show 'coding)
                           (show 'mode) (show 'minor) "  " position)))
        (+ml--escape
         (concat left
                 (if (display-graphic-p)
                     ;; Icons can be wider than a column.
                     (propertize " " 'display
                                 `(space :align-to (- right-margin ,(string-width right))))
                   (make-string (max 0 (- (window-total-width)
                                          (string-width left) (string-width right)))
                                ?\s))
                 right))))))

;; The modules are not compiled, but this runs all the time.
(require 'bytecomp)
(dolist (function '(+ml-render +ml--escape +ml--number +ml--state +ml--icon +ml--name
                    +ml--dir +ml--vc +ml--flymake +ml--flags +ml--process +ml--mode +ml--minor
                    +ml--input +ml--coding +ml--clock +ml--agenda +ml--misc +ml--position))
  (unless (compiled-function-p (symbol-function function))
    (byte-compile function)))

(setq-default mode-line-format '("%e" (:eval (+ml-render))))
(setq mode-line-compact nil)            ; the spaces are needed

(provide 'prelude-modeline)
