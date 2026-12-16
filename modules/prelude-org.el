;; -*- lexical-binding: t; -*-

(iload org-macs org-compat org-faces org-entities org-list org-pcomplete
       org-src org-footnote org-macro ob
       org org-clock org-agenda org-capture
       ol-man ol-doi)

(add-hook 'org-mode-hook #'visual-line-mode)

;; Additional Hyperlinks
(with-eval-after-load 'org
  (require 'ol-man)
  (require 'ol-doi))

;; Basic user options and special org files
(setq org-directory "~/org")
(setq org-agenda-files '("~/org/Todo.org" "~/org" "~/org/Projects/"))
(setq org-agenda-span 13)
(setq org-agenda-start-day "-3d")
(setq org-agenda-todo-ignore-scheduled 'future)
(setq org-agenda-show-future-repeats nil)
;; (setq org-default-notes-file "~/org/notes.org")
;; (setq +org-journal-dir (expand-file-name "journal" org-directory))
;; (setq +org-plan-file (expand-file-name "plan.org" org-directory))

;; Global keys
(global-set-key (kbd "C-c a") 'org-agenda)
(global-set-key (kbd "C-c l") 'org-store-link)
(global-set-key (kbd "C-c c") 'org-capture)
(defhydra hydra-org nil
  "org-mode"
  ("a" org-agenda "agenda" :exit t)
  ("c" org-capture "capture" :exit t)
  ("l" +find-ledger-file "ledger" :exit t)
  ("o" +open-org-dir "open dir" :exit t)
  ("f" +find-org "find file" :exit t)
  ("j" org-journal-new-entry "journal" :exit t))
(global-set-key (kbd "C-c o") 'hydra-org/body)
(defun +open-org-dir ()
  "Open `org-directory' in a dired buffer."
  (interactive)
  (find-file org-directory))
(defun +find-ledger-file ()
  (interactive)
  (find-file (expand-file-name "Ledger/all.dat" org-directory)))


;; Startup options
(setq org-startup-indented t)
(with-eval-after-load 'org (require 'org-tempo)) ; Legacy completion system, e.g. <s tab

;; Editing
(setq org-special-ctrl-a/e t)
(setq org-special-ctrl-k t)
(setq org-return-follows-link t)
(setq org-fold-catch-invisible-edits 'smart)
(setq org-pretty-entities t)

;; Apperance
(use-package org-appear
  :hook (org-mode . org-appear-mode)
  :config (setq org-hide-emphasis-markers t))

;; Prettify files.  Unlike `org-modern', this replaces characters one by
;; one, keeps `org-indent', and works in a terminal.
(setq org-ellipsis " ⋯"
      org-fontify-done-headline t)

(defvar +org-pretty-bullets ["◉" "○" "◈" "◇" "▸"]
  "Bullets for the levels of headings.")

(defun +org-pretty--show (group string &optional face)
  "Show the text matched by GROUP as STRING, with FACE if non-nil.
Return nil, as `font-lock-keywords' expects."
  (add-text-properties (match-beginning group) (match-end group)
                       (list 'display (if face (propertize string 'face face) string)))
  nil)

(defun +org-pretty--table ()
  "Draw the lines of the table row that was matched."
  (let* ((beg (match-beginning 1)) (end (match-end 1))
         (rule (eq (char-after (1+ beg)) ?-)))
    (save-excursion
      (goto-char beg)
      (while (re-search-forward (if rule "[-+|]" "|") end t)
        (let ((pos (1- (point))))
          (put-text-property
           pos (point) 'display
           (pcase (char-after pos)
             ;; New strings, as equal neighbors would be shown only once.
             (?- (string ?─))
             (?+ (string ?┼))
             (_ (string (cond ((not rule) ?│) ((= pos beg) ?├) (t ?┤)))))))))
    nil))

(defvar +org-pretty-keywords
  '(("^\\(\\*+\\)\\* "
     (1 (+org-pretty--show 1 (make-string (- (match-end 1) (match-beginning 1)) ?\s))))
    ("^\\**\\(\\*\\) "
     (1 (+org-pretty--show
         1 (aref +org-pretty-bullets
                 (min (1- (length +org-pretty-bullets))
                      (- (match-beginning 1) (match-beginning 0)))))))
    ("^[ \t]*\\([-+]\\) " (1 (+org-pretty--show 1 (if (eq (char-after (match-beginning 1)) ?-) "•" "◦"))))
    ("^[ \t]*\\(?:[-+*]\\|[0-9]+[.)]\\) +\\(\\[\\([ X-]\\)\\]\\) "
     (1 (+org-pretty--show 1 (pcase (char-after (match-beginning 2))
                               (?X "☑") (?- "◪") (_ "☐"))
                           (if (eq (char-after (match-beginning 2)) ?X) 'success 'org-checkbox))))
    ;; The same glyphs as in the agenda.
    ("\\_<\\(SCHEDULED:\\) +<" (1 (+org-pretty--show 1 "◷" 'success)))
    ("\\_<\\(DEADLINE:\\) +<" (1 (+org-pretty--show 1 "⚑" 'error)))
    ("^[ \t]*\\(#\\+\\(?:begin\\|BEGIN\\)_\\)\\S-" (1 (+org-pretty--show 1 "╭─ " 'shadow)))
    ("^[ \t]*\\(#\\+\\(?:end\\|END\\)_\\)\\S-" (1 (+org-pretty--show 1 "╰─ " 'shadow)))
    ("^[ \t]*\\(-\\{5,\\}\\)[ \t]*$" (1 (+org-pretty--show 1 (make-string 40 ?─) 'shadow)))
    ("^[ \t]*\\(|.*|\\)[ \t]*$" (1 (+org-pretty--table))))
  "Keywords for `+org-pretty-mode'.")

(define-minor-mode +org-pretty-mode
  "Show bullets, checkboxes, tables and blocks with nicer characters.
The text of the file does not change."
  :lighter nil
  (if +org-pretty-mode
      (progn
        (setq-local font-lock-extra-managed-props
                    (cl-adjoin 'display font-lock-extra-managed-props))
        (font-lock-add-keywords nil +org-pretty-keywords 'append))
    (font-lock-remove-keywords nil +org-pretty-keywords))
  (font-lock-flush))
(add-hook 'org-mode-hook #'+org-pretty-mode)

(defvar org-indent--heading-line-prefixes)
(defun +org-indent-blank-stars (&rest _)
  "Indent headings with spaces.  Org uses stars in the background color,
which are visible if the terminal has another background."
  (dotimes (i (length org-indent--heading-line-prefixes))
    (aset org-indent--heading-line-prefixes i
          (subst-char-in-string ?* ?\s (aref org-indent--heading-line-prefixes i)))))
(advice-add 'org-indent--compute-prefixes :after #'+org-indent-blank-stars)

;; Agenda appearance.  Each entry has columns: the category, the time or
;; what is due, the TODO keyword and the priority as badges, and the
;; title.  Tags are badges at the right edge of the window.
(defface +org-agenda-tag
  '((((background dark)) :background "#4a3818" :foreground "#f0c27b")
    (t :background "#f6dcb4" :foreground "#7a4a00"))
  "Face for tags of the entry itself in the agenda."
  :group 'org-agenda)

(defface +org-agenda-inherited-tag
  '((((background dark)) :background "#2a2824" :foreground "#8f846f")
    (t :background "#eee8de" :foreground "#8a7a62"))
  "Face for inherited tags in the agenda."
  :group 'org-agenda)

(defface +org-agenda-keyword
  '((((background dark)) :background "#8e1f1f" :foreground "#ffffff")
    (t :background "#a51d1d" :foreground "#ffffff"))
  "Face for TODO keywords in the agenda."
  :group 'org-agenda)

(defface +org-agenda-doing-keyword
  '((((background dark)) :background "#1f5c8c" :foreground "#ffffff")
    (t :background "#2a6fa8" :foreground "#ffffff"))
  "Face for the DOING keyword in the agenda."
  :group 'org-agenda)

(defface +org-agenda-done-keyword
  '((((background dark)) :background "#333333" :foreground "#8a8a8a")
    (t :background "#e4e4e4" :foreground "#8a8a8a"))
  "Face for done keywords in the agenda."
  :group 'org-agenda)

(defface +org-agenda-priority
  '((((background dark)) :background "#6a3fa0" :foreground "#ffffff")
    (t :background "#7b4bb5" :foreground "#ffffff"))
  "Face for the priority #A in the agenda."
  :group 'org-agenda)

(defface +org-agenda-low-priority
  '((((background dark)) :background "#3b3550" :foreground "#c8bfe0")
    (t :background "#e2dcf0" :foreground "#4b3f70"))
  "Face for other priorities in the agenda."
  :group 'org-agenda)

(defface +org-agenda-wait-keyword
  '((((background dark)) :background "#8a6d00" :foreground "#ffffff")
    (t :background "#f2d24b" :foreground "#4a3a00"))
  "Face for the WAIT keyword in the agenda."
  :group 'org-agenda)

(defvar +org-agenda-keyword-faces
  '(("DOING" . +org-agenda-doing-keyword)
    ("WAIT" . +org-agenda-wait-keyword))
  "Alist from TODO keywords to faces of their badges.
Others use `+org-agenda-keyword', or `+org-agenda-done-keyword' if done.")

(defconst +org-agenda-category-width 14)
(defconst +org-agenda-when-width 11)
(defconst +org-agenda-keyword-column (+ 2 +org-agenda-category-width 1
                                        +org-agenda-when-width 1)
  "Column of the TODO keyword: after the indentation, category and time.")
(defconst +org-agenda-priority-column (+ +org-agenda-keyword-column 8))
(defconst +org-agenda-title-column (+ +org-agenda-priority-column 5))

(setq org-agenda-show-all-dates nil     ; only days that have something
      org-agenda-format-date #'+org-agenda-format-date
      org-agenda-day-face-function
      (lambda (_date) '(:inherit (bold font-lock-keyword-face) :underline t))
      org-agenda-prefix-format
      (mapcar (lambda (type)
                ;; "%.0t" shows nothing, but makes Org remove the time from
                ;; the title.
                (cons type (format "  %%(+org-agenda-prefix time extra category %s)%%?.0t"
                                   (if (eq type 'agenda) "nil" "(or effort \"\")"))))
              '(agenda todo tags search))
      ;; `+org-agenda-prefix' shows these in the time column.
      org-agenda-scheduled-leaders '("Today" "Late %dd")
      org-agenda-deadline-leaders '("Deadline" "In %dd" "Over %dd")
      ;; `+org-agenda-prettify' shows tags and priorities as badges.
      org-agenda-remove-tags t
      org-agenda-fontify-priorities nil
      org-agenda-block-separator ""
      org-agenda-time-leading-zero t
      ;; No lines for hours, only for the current time.
      org-agenda-time-grid '((daily today require-timed) () "" "")
      ;; `+org-agenda-prettify' draws a line through it.
      org-agenda-current-time-string "now")

(defun +org-agenda-format-date (date)
  "Return the heading for DATE, a list (MONTH DAY YEAR)."
  (let* ((day (calendar-absolute-from-gregorian date))
         (time (org-time-from-absolute day))
         (relative (pcase (- day (org-today))
                     (0 "Today") (1 "Tomorrow") (-1 "Yesterday"))))
    (concat (format-time-string "%A, %-d %b %Y" time)
            (and relative (concat " · " relative))
            (format-time-string " · W%V" time))))

(defun +org-agenda--pad (string width)
  "Truncate or pad STRING to WIDTH columns."
  (truncate-string-to-width string width nil ?\s "…"))

(defvar +org-agenda-generic-categories '("Project")
  "Categories that are shown as the title of the file instead.")

(defun +org-agenda--denote-title (name)
  "Return the title in NAME if it is a Denote file name, otherwise nil."
  (when (string-match "\\`[0-9]\\{8\\}T[0-9]\\{6\\}--\\([^_.]*\\)" name)
    (string-replace "-" " " (match-string 1 name))))

(defun +org-agenda--category-name (category)
  "Return a short name for CATEGORY of the entry at point.
For a Denote file, this is the title in its name."
  (let* ((name (if (stringp category) category ""))
         (file (and (member name +org-agenda-generic-categories)
                    (derived-mode-p 'org-mode)
                    (buffer-file-name (buffer-base-buffer))))
         (name (or (and file (+org-agenda--denote-title
                              (file-name-nondirectory file)))
                   (+org-agenda--denote-title name)
                   name)))
    (if (string-empty-p name)
        name
      (concat (upcase (substring name 0 1)) (substring name 1)))))

(defun +org-agenda--when-face (extra)
  "Return the face for the leader EXTRA of an agenda entry."
  (cond ((string-match-p "\\`\\(?:Over\\|Deadline\\)" extra) 'error)
        ((string-prefix-p "Late" extra) 'warning)
        ((string-prefix-p "In " extra) 'default)
        (t 'shadow)))

(defun +org-agenda--days-from-today (time)
  "Return the number of days from today until TIME, or nil if TIME is nil."
  (and time (- (time-to-days time) (org-today))))

(defun +org-agenda--overdue ()
  "Return how late the entry at point is, like \"Over 3d\", or nil.
\"Over\" is for a deadline and \"Late\" for a scheduled date."
  (let ((deadline (+org-agenda--days-from-today (org-get-deadline-time (point))))
        (scheduled (+org-agenda--days-from-today (org-get-scheduled-time (point)))))
    (cond ((and deadline (< deadline 0)) (format "Over %dd" (- deadline)))
          ((and scheduled (< scheduled 0)) (format "Late %dd" (- scheduled))))))

(defun +org-agenda--task-when (effort)
  "Return the time column for the task at point in a list of tasks.
This is how late it is, otherwise its EFFORT, otherwise when it is due."
  (when (derived-mode-p 'org-mode)
    (or (+org-agenda--overdue)
        (and effort (not (string-empty-p effort)) effort)
        (pcase (+org-agenda--days-from-today (org-get-deadline-time (point)))
          ('nil nil)
          (0 "Deadline")
          (days (format "In %dd" days))))))

(defun +org-agenda-prefix (time extra category &optional effort)
  "Return what is shown before the title of an agenda entry.
TIME, EXTRA and CATEGORY are those of `org-agenda-format-item'.  EFFORT
is non-nil in lists of tasks, and then a string, maybe empty."
  (pcase-let* ((`(,start ,end) (split-string time "-"))
               (extra (string-trim (or extra "")))
               (timed (not (string-empty-p start)))
               (when (cond (timed (if end (concat start "-" end) start))
                           ((not (string-empty-p extra)) extra)
                           (effort (or (+org-agenda--task-when effort) ""))
                           ((equal category "") "")
                           (t "All day"))))
    (concat (propertize (+org-agenda--pad
                         (+org-agenda--category-name category)
                         +org-agenda-category-width)
                        '+org-agenda-face 'shadow)
            " "
            (propertize (+org-agenda--pad when +org-agenda-when-width)
                        '+org-agenda-when t
                        '+org-agenda-face (if timed
                                              'default
                                            (+org-agenda--when-face when)))
            " ")))

;; The view `C-c a n': today, what is late, and what to do next.
(defun +org-agenda--skip-unless (keep)
  "Skip the entry at point unless KEEP returns non-nil there.
For `org-agenda-skip-function'."
  (unless (save-excursion (funcall keep))
    (or (outline-next-heading) (point-max))))

(defvar +org-agenda-reading-files "--\\(?:papers\\|read\\)\\(?:__\\|\\.org\\)"
  "Regexp for files whose tasks are things to read.
They are in the view `C-c a r' instead of among the next actions.")

(defun +org-agenda--reading-p ()
  "Return non-nil if the entry at point is something to read."
  (string-match-p +org-agenda-reading-files
                  (or (buffer-file-name (buffer-base-buffer)) "")))

(defun +org-agenda--group ()
  "Return the group of the next action at point.
It is one of `waiting', `focus' (in progress, or priority A),
`reading', `project', or `single'.  What is being read is in focus."
  (cond ((equal (org-get-todo-state) "WAIT") 'waiting)
        ((equal (org-get-todo-state) "DOING") 'focus)
        ((+org-agenda--reading-p) 'reading)
        ((eq (org-element-property :priority (org-element-at-point)) ?A)
         'focus)
        ((member "project" (org-get-tags)) 'project)
        (t 'single)))

(defun +org-agenda--subheader (text)
  "Return TEXT as the header of a group within a block of the agenda."
  (propertize (concat "\n  " (upcase text)) '+org-agenda-subheader t))

(defun +org-agenda--next-actions (group header &optional first)
  "Return a block of the agenda for the next actions in GROUP.
HEADER is the header of the group.  The FIRST group starts the section."
  `(todo ""
         ((org-agenda-overriding-header
           ,(concat (and first "\nNext Actions") (+org-agenda--subheader header)))
          (org-agenda-block-separator ,(and first ?─))
          ;; Scheduled tasks and near deadlines are in the schedule.
          (org-agenda-todo-ignore-scheduled 'all)
          (org-agenda-todo-ignore-deadlines 'near)
          (org-agenda-skip-function
           '(+org-agenda--skip-unless
             (lambda () (eq (+org-agenda--group) ',group)))))))

(setq org-agenda-custom-commands
      `(("n" "Today and next actions"
         ((agenda ""
                  ((org-agenda-overriding-header "Schedule")
                   (org-agenda-span 'day)
                   (org-agenda-start-day nil)
                   (org-agenda-show-all-dates t)
                   ;; Those are in the next block.  Habits are not, so
                   ;; show them for as long as they are late.
                   (org-scheduled-past-days 0)
                   (org-deadline-past-days 0)
                   (org-habit-scheduled-past-days 10000)))
          (todo ""
                ((org-agenda-overriding-header "\nOverdue & Missed\n")
                 (org-agenda-block-separator ?─)
                 (org-agenda-skip-function
                  '(+org-agenda--skip-unless
                    (lambda () (and (not (org-is-habit-p)) (+org-agenda--overdue)))))))
          ,(+org-agenda--next-actions 'focus "Focus (#A, DOING)" t)
          ,(+org-agenda--next-actions 'waiting "Waiting")
          ,(+org-agenda--next-actions 'project "Projects")
          ,(+org-agenda--next-actions 'single "Single actions")))
        ;; Things to read are not next actions, so they have a view of
        ;; their own.
        ("r" "To read"
         ((todo ""
                ((org-agenda-overriding-header "To Read\n")
                 (org-agenda-sorting-strategy
                  '(todo-state-up priority-down category-keep))
                 (org-agenda-skip-function
                  '(+org-agenda--skip-unless #'+org-agenda--reading-p))))))))

(defun +org-agenda--apply-faces (start end)
  "Apply the faces that `+org-agenda-prefix' chose between START and END.
Org replaces the faces of the prefix, so they are stored in another
property."
  (let ((pos start))
    (while (< pos end)
      (let ((next (next-single-property-change pos '+org-agenda-face nil end))
            (face (get-text-property pos '+org-agenda-face)))
        (when face
          (put-text-property pos next 'face face))
        (setq pos next)))))

(defun +org-agenda-mode-setup ()
  "Use colors only for what is due."
  (setq-local truncate-lines t)
  (pcase-dolist (`(,face . ,new) '((org-scheduled . default)
                                   (org-scheduled-today . default)
                                   (org-upcoming-deadline . default)
                                   (org-upcoming-distant-deadline . default)
                                   (org-scheduled-previously . warning)
                                   (org-imminent-deadline . warning)
                                   (org-agenda-done . shadow)))
    (face-remap-set-base face new)))
(add-hook 'org-agenda-mode-hook #'+org-agenda-mode-setup)

(defun +org-agenda-prettify ()
  "Show badges and tags, and separate days.
Org calls this for the whole agenda, and for single lines that changed."
  (let ((inhibit-read-only t))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (cond ((org-get-at-bol 'org-hd-marker)
               (+org-agenda-prettify-line))
              ((looking-at-p "─+$")
               (put-text-property (point) (line-end-position) 'face 'shadow))
              ((get-text-property (point) '+org-agenda-subheader)
               (put-text-property (point) (line-end-position)
                                  'face '(:inherit shadow :weight bold)))
              ((and (org-get-at-bol 'time-of-day)
                    (text-property-any (point) (line-end-position)
                                       'face 'org-agenda-current-time))
               (+org-agenda--now-line))
              ((org-get-at-bol 'org-agenda-date-header)
               (unless (or (bobp) (eq (char-before (1- (point))) ?\n))
                 ;; The point must stay at the heading.
                 (insert-before-markers
                  (apply #'propertize "\n" (text-properties-at (1- (point))))))))
        (forward-line 1)))))
(add-hook 'org-agenda-finalize-hook #'+org-agenda-prettify)

(defun +org-agenda--rule (width)
  "Return a line WIDTH columns wide."
  (propertize (make-string (max 0 width) ?─) 'face 'org-agenda-current-time))

(defun +org-agenda--now-line ()
  "Draw a line through the current time at point, across the window."
  (let ((start (point)))
    (when (and (not (get-text-property start '+org-agenda-pretty))
               (looking-at "\\( *\\)\\([0-9:]+\\)\\( +\\)now"))
      (put-text-property start (1+ start) '+org-agenda-pretty t)
      (put-text-property (match-beginning 1) (match-end 1) 'display
                         (concat "  " (+org-agenda--rule
                                       (- (match-end 1) start 3))
                                 " "))
      (put-text-property (match-beginning 3) (match-end 3) 'display
                         (concat " " (+org-agenda--rule
                                      (- (match-end 3) (match-beginning 3) 2))
                                 " "))
      (add-face-text-property (match-beginning 2) (match-end 0) 'bold)
      (save-excursion
        (goto-char (match-end 0))
        (insert (propertize
                 " " 'display
                 (concat " " (+org-agenda--rule
                              (- (window-max-chars-per-line)
                                 (current-column) 3)))))))))

(defun +org-agenda--align (start end column)
  "Show the text from START to END as space up to COLUMN."
  (put-text-property start end 'display `(space :align-to ,column)))

(defun +org-agenda--badge (start end text face)
  "Show the text from START to END as a badge with TEXT and FACE."
  (put-text-property start end 'display
                     (propertize (concat " " text " ") 'face face)))

(defun +org-agenda-prettify-line ()
  "Prettify the agenda entry at point."
  (let* ((start (point))
         (end (line-end-position))
         (title (text-property-any start end 'org-heading t)))
    (unless (or (= start end) (get-text-property start '+org-agenda-pretty))
      (put-text-property start (1+ start) '+org-agenda-pretty t)
      (+org-agenda--apply-faces start (or title end))
      (when (org-get-at-bol 'org-habit-p)
        (+org-agenda--show-habit start (or title end)))
      (when (and title (> title start))
        (+org-agenda--badges title end))
      (+org-agenda--insert-tags end))))

(defun +org-agenda--badges (title end)
  "Show the TODO keyword and priority at TITLE as badges in columns.
END is the end of the line."
  (save-excursion
    (goto-char title)
    (let ((state (org-get-at-bol 'todo-state))
          ;; The space before the next column.
          (gap (1- title)))
      (when (and state (looking-at (concat (regexp-quote state) "\\( +\\)")))
        (+org-agenda--badge
         (point) (match-beginning 1) state
         (cond ((cdr (assoc state +org-agenda-keyword-faces)))
               ((member state org-done-keywords-for-agenda)
                '+org-agenda-done-keyword)
               (t '+org-agenda-keyword)))
        (setq gap (match-beginning 1))
        (goto-char gap))
      (when (looking-at " *\\(\\[#\\(.\\)\\]\\)\\( +\\)")
        (+org-agenda--align gap (max (1+ gap) (match-beginning 1))
                            +org-agenda-priority-column)
        (+org-agenda--badge (match-beginning 1) (match-end 1)
                            (concat "#" (match-string 2))
                            (if (equal (match-string 2) "A")
                                '+org-agenda-priority
                              '+org-agenda-low-priority))
        (setq gap (match-beginning 3))
        (goto-char gap))
      (skip-chars-forward " " end)
      (+org-agenda--align gap (max (1+ gap) (point))
                          +org-agenda-title-column))))

;; Habits.  `+org-agenda-prettify' draws the consistency graph on a row
;; of its own under the title, as Org's would overwrite the columns.
(with-eval-after-load 'org-agenda
  (require 'org-habit)
  (advice-add 'org-habit-insert-consistency-graphs :override #'ignore))
(setq org-habit-preceding-days 21
      org-habit-following-days 7)

(defvar +org-habit-face-sources
  '((clear . font-lock-function-name-face) (ready . success)
    (alert . warning) (overdue . error))
  "The faces whose foregrounds color each state of the habit graph.")

(defun +org-habit--mix (color amount)
  "Return COLOR mixed with the background, keeping AMOUNT of COLOR."
  (require 'color)
  (let* ((bg (face-attribute 'default :background nil t))
         (bg (or (and (stringp bg) (color-name-to-rgb bg))
                 ;; A terminal with its own background: guess from the mode.
                 (if (eq (frame-parameter nil 'background-mode) 'light)
                     '(1.0 1.0 1.0)
                   '(0.12 0.12 0.18))))
         (fg (color-name-to-rgb color)))
    (when fg
      (apply #'color-rgb-to-hex
             (append (cl-mapcar (lambda (a b) (+ (* amount a) (* (- 1 amount) b)))
                                fg bg)
                     '(2))))))

(defun +org-habit-set-faces (&rest _)
  "Color the habit graph from the theme: muted days past, fainter days ahead."
  (when (featurep 'org-habit)
    (pcase-dolist (`(,state . ,source) +org-habit-face-sources)
      (let ((color (face-attribute source :foreground nil t)))
        (when (stringp color)
          (pcase-dolist (`(,suffix . ,amount) '(("" . 0.45) ("-future" . 0.18)))
            (when-let* ((mixed (+org-habit--mix color amount)))
              (set-face-attribute
               (intern (format "org-habit-%s%s-face" state suffix)) nil
               :background mixed :foreground color))))))))

(with-eval-after-load 'org-habit
  (+org-habit-set-faces))
(add-hook 'enable-theme-functions #'+org-habit-set-faces)

(defun +org-agenda--habit-graph ()
  "Return the consistency graph of the habit at point, or nil."
  (when-let* ((habit (org-get-at-bol 'org-habit-p)))
    (let ((moment (time-subtract nil (* 3600 org-extend-today-until))))
      (org-habit-build-graph
       habit
       (time-subtract moment (days-to-time org-habit-preceding-days))
       moment
       (time-add moment (days-to-time org-habit-following-days))))))

(defun +org-agenda--show-habit (start end)
  "Show \"Habit\" in the time column of the line from START to END.
A habit that is late keeps the days, as in \"Habit 3d\", and one at a
time of day keeps the time."
  (when-let* ((from (text-property-any start end '+org-agenda-when t))
              (to (or (text-property-not-all from end '+org-agenda-when t) end))
              (when (string-trim (buffer-substring-no-properties from to)))
              ((not (string-match-p "\\`[0-9]" when))))
    (let* ((late (string-match "\\`Late \\(.*\\)" when))
           (text (if late (concat "Habit " (match-string 1 when)) "Habit")))
      (put-text-property from to 'display
                         (propertize (+org-agenda--pad text (- to from))
                                     'face (if late 'warning 'shadow))))))

(defun +org-agenda--insert-at-eol (string)
  "Insert STRING at the end of the line, with the properties of the line."
  (save-excursion
    (let ((properties (text-properties-at (line-beginning-position))))
      (dolist (property '(face display +org-agenda-pretty +org-agenda-when
                               +org-agenda-face))
        (setq properties (org-plist-delete properties property)))
      (end-of-line)
      (insert (apply #'propertize string properties)))))

(defvar +org-agenda-detail-properties
  '(("LOCATION" . "@ ") ("DELEGATED" . "→ "))
  "Properties shown dimmed before the tags, with their prefixes.")

(defun +org-agenda--details ()
  "Return the details of the entry at point, from its properties."
  (when-let* ((marker (org-get-at-bol 'org-hd-marker))
              ((buffer-live-p (marker-buffer marker))))
    (string-join
     (delq nil (mapcar (pcase-lambda (`(,property . ,prefix))
                         (when-let* ((value (org-entry-get marker property)))
                           (concat prefix value)))
                       +org-agenda-detail-properties))
     "  ")))

(defun +org-agenda--insert-tags (_end)
  "Insert the tags of the entry at point as badges at the right edge.
Tags of the entry itself come first, inherited ones are dimmed.  For
a habit, also insert its consistency graph under the title."
  (let* ((tags (org-get-at-bol 'tags))
         (inherited (seq-filter (lambda (tag)
                                  (get-text-property 0 'inherited tag))
                                tags))
         (badges
          (mapconcat
           (lambda (tag)
             (propertize (concat " " (substring-no-properties tag) " ")
                         'face (if (memq tag inherited)
                                   '+org-agenda-inherited-tag
                                 '+org-agenda-tag)))
           (append (seq-difference tags inherited #'eq) inherited)
           " "))
         (details (+org-agenda--details))
         (badges (if (member details '(nil ""))
                     badges
                   (concat (propertize details 'face 'shadow)
                           (and (not (string-empty-p badges)) "  ")
                           badges)))
         (graph (+org-agenda--habit-graph)))
    (unless (string-empty-p badges)
      (+org-agenda--insert-at-eol
       (concat "  "
               (propertize " " 'display
                           `(space :align-to
                                   (- right ,(1+ (string-width badges)))))
               badges)))
    (when graph
      (+org-agenda--insert-at-eol
       (propertize " " 'display
                   (concat "\n" (make-string +org-agenda-title-column ?\s)
                           graph))))))

;; LaTeX preview
(setq org-latex-preview-ltxpng-directory (no-littering-expand-var-file-name "org/ltxpng"))
(setq org-preview-latex-default-process 'xelatex)
(when k|mac
  (with-eval-after-load 'org
    (setq org-format-latex-options (plist-put org-format-latex-options :scale 1.75))))
(use-package org-xlatex
  :when (featurep 'xwidget-internal)
  :load-path "lisp/org-xlatex"
  :after (org)
  :hook (org-mode . org-xlatex-mode)
  :hook (markdown-mode . org-xlatex-mode))


;; Org-mode editing
(defun +org-table-column-from-rectangle ()
  "Insert killed rectangle as cells in org table column."
  (interactive)
  (let ((lines (split-string (current-kill 0) "\n")))
    (dolist (line lines)
      (insert line)
      (org-table-next-row))))

;; WAIT is for what someone else has to do first; Org asks for a note
;; saying what.  CANCELLED is done, but struck through.
(setq org-todo-keywords
      '((sequence "TODO(t)" "DOING(d)" "WAIT(w@)" "|" "DONE(D)" "CANCELLED(c@)"))
      org-todo-keyword-faces
      '(("DOING" . (:inherit (bold font-lock-function-name-face)))
        ("WAIT" . (:inherit (bold warning)))))

;; Record when tasks are done, and the notes and repeats of habits, in a
;; drawer.  `org-habit' reads the consistency graph from it.
(setq org-log-done 'time
      org-log-into-drawer t
      org-log-repeat 'time)

;; Denote file names are long, so name files in `org-directory' by their
;; title instead.
(defun +org-denote-file (title)
  "Return the Denote file in `org-directory' with TITLE, like \"read\"."
  (car (directory-files
        org-directory t
        (concat "\\`[0-9]\\{8\\}T[0-9]\\{6\\}--" (regexp-quote title)
                "\\(?:__.*\\)?\\.org\\'"))))

(defun +org-read-file ()
  "Return the reading list."
  (+org-denote-file "read"))

;; Refile into any agenda file, the reading list, or a project, by
;; completing a path like "Todo.org/Inbox".
(setq org-refile-targets
      '((org-agenda-files :maxlevel . 2)
        (+org-read-file :maxlevel . 1))
      org-refile-use-outline-path 'file
      org-outline-path-complete-in-steps nil
      org-refile-allow-creating-parent-nodes 'confirm
      org-refile-use-cache nil)

;; Archive finished items under the same headings in FILE_archive.
(setq org-archive-subtree-add-inherited-tags t)
(font-lock-add-keywords 'org-mode
                        '(("^\\*+ \\(CANCELLED +.*\\)$"
                           1 '(:strike-through t) prepend)))

;; (org) Speed Keys
(setq org-use-speed-commands
      (lambda () (and (looking-at org-outline-regexp) (looking-back "^\\**"))))


;; Capture templates
(setq org-capture-templates
      '(("t" "Task" entry
         (file+headline "~/org/Todo.org" "Inbox")
         "* TODO %?
SCHEDULED: %t")
        ("l" "Task about what is at point" entry
         (file+headline "~/org/Todo.org" "Inbox")
         "* TODO %?
SCHEDULED: %t
%a")
        ("r" "Read later" entry
         (file+headline +org-read-file "Inbox")
         "* TODO %?")
        ("a" "ABC episode" entry
         (file+olp+datetree "~/org/abc.org")
         "* %<%H:%M> %^{Episode}
:PROPERTIES:
:CONTEXT: %^{Context|work|leisure|social|daily-life|rest|other}
:TRIGGER: %^{Trigger|task|reminder|interruption|difficulty|uncertainty|feedback|conflict|temptation|memory|unfinished|other}
:EMOTION: %^{Emotion|aversion|anxiety|fear|anger|sadness|shame|guilt|frustration|boredom|relief|joy|unclear|none}
:BEHAVIOR: %^{Behavior|avoidance|distraction|rumination|withdrawal|confrontation|engagement|inaction|other}
:END:
- A (Activating event) :: %?
- B (Beliefs/thoughts) :: 
- C (Emotional and behavioral response) :: 
- Immediate consequence :: 
- Delayed consequence :: 
- Intervention :: 
- Outcome :: 
"
         :empty-lines 1)))

(defun +org-abc-count (property)
  (let ((counts (make-hash-table :test 'equal))
        rows)
    (org-map-entries
     (lambda ()
       (when-let ((value (org-entry-get nil property)))
         (cl-incf (gethash value counts 0))))
     nil 'file)
    (maphash
     (lambda (key count)
       (push (list key count) rows))
     counts)
    (sort rows (lambda (a b) (> (cadr a) (cadr b))))))

;; Babel
(defun +org-babel-execute-src-block (&optional _arg info _params)
  "Load language if needed"
  (let* ((lang (nth 0 info))
         (sym (if (member (downcase lang) '("c" "cpp" "c++")) 'C (intern lang)))
         (backup-languages org-babel-load-languages))
    ;; - (LANG . nil) 明确禁止的语言，不加载。
    ;; - (LANG . t) 已加载过的语言，不重复载。
    (unless (assoc sym backup-languages)
      (condition-case err
          (progn
            (org-babel-do-load-languages 'org-babel-load-languages (list (cons sym t)))
            (setq-default org-babel-load-languages (append (list (cons sym t)) backup-languages)))
        (file-missing
         (setq-default org-babel-load-languages backup-languages)
         err)))))
(advice-add 'org-babel-execute-src-block :before '+org-babel-execute-src-block)
(setq org-babel-load-languages
      '((emacs-lisp . t)
        (C . t)
        (rust . t)
        (python . t)
        (dot . t)
        (d2 . t)))
(setq org-babel-python-command "python3")
(use-package ob-d2 :defer t)
(use-package d2-mode :defer t)

(use-package deft
  :after org
  :config
  (setopt deft-recursive t
          deft-use-filter-string-for-filename t
          deft-default-extension "org"
          deft-directory org-directory
          deft-strip-summary-regexp ":PROPERTIES:\n\\(.+\n\\)+:END:\n"
          deft-use-filename-as-title t))

(use-package org-download
  :disabled                             ; not used atm
  :after (org)
  :custom
  (org-download-image-dir "./images"))

;; Fix cdlatex
(define-advice texmathp (:before-until () org-cdlatex-fix)
  "In org-cdlatex-mode, call `org-inside-LaTeX-fragment-p'."
  (and (bound-and-true-p org-cdlatex-mode) (org-inside-LaTeX-fragment-p)))


;;; CTeX support
(with-eval-after-load 'org
  (require 'ox-latex)
  (setq org-latex-compiler "xelatex")
  (add-to-list 'org-latex-classes
	       '("ctexart"
		 "\\documentclass{ctexart}
[PACKAGES]
[EXTRA]"
		 ("\\section{%s}" . "\\section*{%s}")
		 ("\\subsection{%s}" . "\\subsection*{%s}")
		 ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
		 ("\\paragraph{%s}" . "\\paragraph*{%s}")
		 ("\\subparagraph{%s}" . "\\subparagraph*{%s}"))))


;; For logseq-open-in-emacs, see https://github.com/ksqsf/logseq-open-in-emacs
(use-package org-protocol
  :defer 10
  :ensure org
  :config
  (add-to-list 'org-protocol-protocol-alist
               '("org-find-file" :protocol "find-file" :function org-protocol-find-file :kill-client nil))

  (defun org-protocol-find-file-fix-wsl-path (path)
    "Change Windows-style paths to WSL-style paths if inside WSL."
    (if (not (string-match-p "-[Mm]icrosoft" operating-system-release))
        path
      (save-match-data
        (if (/= 0 (string-match "^\\([a-zA-Z]\\):\\(/.*\\)" path))
            path
          (let ((volume (match-string-no-properties 1 path))
                (abspath (match-string-no-properties 2 path)))
            (format "/mnt/%s%s" (downcase volume) abspath))))))

  (defun org-protocol-find-file (fname)
    "Process org-protocol://find-file?path= style URL."
    (let* ((parsed (org-protocol-parse-parameters fname nil '(:path :anchor)))
           (f (plist-get parsed :path))
           (anchor (plist-get parsed :anchor))
           (anchor-re (and anchor (concat "\\(-\\|\\*\\) " (regexp-quote anchor)))))
      (find-file (org-protocol-find-file-fix-wsl-path f))
      (raise-frame)
      (select-frame-set-input-focus (selected-frame))
      (unhighlight-regexp t)
      (highlight-regexp anchor-re)
      (when anchor
        (or (re-search-forward anchor-re nil t 1)
            (re-search-backward anchor-re nil t 1))))))


;; Citation and Bibliography
;;
;; Usage:
;; 1. Cite with M-x org-cite-insert (C-c C-x @)
;; 2. #+PRINT_BIBLIOGRAPHY:
(use-package citeproc :after (org))
(with-eval-after-load 'org
  (require 'oc-bibtex)
  (require 'citeproc)
  (setq org-cite-global-bibliography `(,(expand-file-name "Research/all.bib" org-directory)))
  (setq org-cite-export-processors '((t csl))))

(use-package ebib
  :defer t
  :bind (("C-c e" . ebib)
         :map ebib-index-mode-map
         ("B" . ebib-biblio-import-doi))
  :custom
  (ebib-preload-bib-files `(,(expand-file-name "Research/all.bib" org-directory)))
  (ebib-notes-storage 'one-file-per-note)
  (ebib-notes-directory (expand-file-name "Research" org-directory))
  (ebib-notes-use-org-capture nil)
  (ebib-notes-template
   "* %T\n:PROPERTIES:\nID: %(org-id-new)\n%K\n:END:\n%%?\n")
  
  (require 'ebib-biblio)
  (setq ebib-reading-list-file (expand-file-name "Read.org" org-directory)))


(use-package org-preview-html
  :defer t
  :commands (org-preview-html-mode)
  :config
  (setq org-preview-html-viewer 'xwidget))


(defun +find-org ()
  "Find or create an org file."
  (interactive)
  (let ((default-directory org-directory))
    (project-find-file)))


;; I shall discuss this with the org devs later:

;; (defvar +org-resource-dir (expand-file-name "~/MEGA"))
;; (setenv "RESOURCE" +org-resource-dir)
;; (advice-add 'org-store-link :around
;;             (lambda (oldfun &rest args)
;;               (let ((directory-abbrev-alist
;;                      (append (list (cons +org-resource-dir "$RESOURCE"))
;;                              directory-abbrev-alist)))
;;                 (apply oldfun args))))



(use-package denote
  :ensure t
  :hook (dired-mode . denote-dired-mode)
  :bind
  ( :map global-map
    ("C-c n n" . denote)
    ("C-c n t" . denote-template)
    ("C-c n f" . denote-open-or-create)
    ("C-c n r" . denote-rename-file)
    ("C-c n R" . denote-rename-file-using-front-matter)
    ("C-c n i" . denote-link-or-create)
    ("C-c n I" . denote-add-links)
    ("C-c n b" . denote-backlinks)
    ("C-c n d" . denote-dired)
    ("C-c n g" . denote-grep)
    ("C-c n q c" . denote-query-contents-link)
    ("C-c n q f" . denote-query-filenames-link)
    :map dired-mode-map
    ("C-c C-d C-i" . denote-dired-link-marked-notes)
    ("C-c C-d C-r" . denote-dired-rename-files)
    ("C-c C-d C-k" . denote-dired-rename-marked-files-with-keywords)
    ("C-c C-d C-R" . denote-dired-rename-marked-files-using-front-matter))
  :config
  (setq denote-directory org-directory)
  (setq denote-use-directory (expand-file-name "Roam" denote-directory))  ; By default, create new notes in ./Roam
  (setq denote-known-keywords
        '("personal" "work" "project"
          "research" "book" "paper" "review"
          "gtd"
          "people"))
  (setq denote-save-buffers t)
  (setq denote-date-prompt-use-org-read-date t)
  (denote-rename-buffer-mode 1))

(use-package denote-journal
  :ensure t
  :commands (denote-journal-new-or-existing-entry
             denote-journal-link-or-create-entry)
  :hook (calendar-mode . denote-journal-calendar-mode)
  :bind ("C-c n j" . denote-journal-new-or-existing-entry)
  :config
  (setq denote-journal-directory (expand-file-name "Journal" denote-directory)
        denote-journal-keyword "journal"
        denote-journal-title-format "%Y-%m-%d %A"))

(use-package consult-denote
  :after denote
  :config
  (consult-denote-mode +1))

(use-package denote-explore
  :after denote)


(provide 'prelude-org)
