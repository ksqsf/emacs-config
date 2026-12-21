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
(setq org-deadline-warning-days 100)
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
  ("p" +org-new-project "new project" :exit t)
  ("s" +org-project-set-status "project status" :exit t))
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

(defun +org-agenda--cmp-reading-state (a b)
  "Compare agenda entries A and B by how far reading them has come.
DOING comes first, then NEXT, TODO and WAIT."
  (let ((rank (lambda (entry)
                (or (seq-position '("DOING" "NEXT" "TODO" "WAIT" "WAITING")
                                  (get-text-property 1 'todo-state entry))
                    5))))
    (let ((ra (funcall rank a)) (rb (funcall rank b)))
      (cond ((< ra rb) -1)
            ((> ra rb) +1)))))

;; A project file has a status, in a line like "#+status: someday".
;; Only active projects have next actions.
(defconst +org-project-statuses '("active" "someday" "paused" "done")
  "The statuses of a project.  The first is the default.")

(defvar-local +org-project--keywords-cache nil
  "The keywords of the project in this buffer, as (TICK . ALIST).")

(defun +org-project--keyword (keyword)
  "Return the value of KEYWORD, like \"STATUS\", in this project, or nil.
They are cached, as the agenda asks for each entry."
  (let ((tick (buffer-chars-modified-tick)))
    (unless (eql (car +org-project--keywords-cache) tick)
      (setq +org-project--keywords-cache
            (cons tick (org-collect-keywords '("STATUS" "PRIORITY")))))
    (cadr (assoc keyword (cdr +org-project--keywords-cache)))))

(defun +org-project-status ()
  "Return the status of the project in this buffer, or nil if none."
  (when (member "project" org-file-tags)
    (or (+org-project--keyword "STATUS") (car +org-project-statuses))))

;; Among next actions of the same priority, those of projects with
;; "#+priority: A" come first, and those with C last.
(defun +org-project-priority ()
  "Return the priority of the project in this buffer, as a character."
  (let ((priority (+org-project--keyword "PRIORITY")))
    (if (and priority (string-match "\\`[A-Ca-c]" priority))
        (upcase (aref priority 0))
      ?B)))

(defun +org-agenda--cmp-project (a b)
  "Compare the agenda lines A and B by the priority of their projects.
For `org-agenda-cmp-user-defined'."
  (let ((pa (+org-agenda--line-project-priority a))
        (pb (+org-agenda--line-project-priority b)))
    (cond ((< pa pb) -1) ((> pa pb) 1))))

(defun +org-agenda--line-project-priority (line)
  "Return the priority of the project of the agenda LINE."
  (let ((marker (get-text-property 0 'org-marker line)))
    (if (and marker (marker-buffer marker))
        (with-current-buffer (marker-buffer marker) (+org-project-priority))
      ?B)))

;; The inbox has what is not clarified yet.  Clarifying it moves it to
;; "* Tasks" of this file, of a project, or elsewhere.
(defvar +org-inbox-file "~/org/Todo.org"
  "The file whose heading \"* Inbox\" is the inbox.")

(defun +org-inbox-p ()
  "Return non-nil if the entry at point is in the inbox."
  (and (equal (buffer-file-name (buffer-base-buffer))
              (expand-file-name +org-inbox-file))
       (equal (car (org-get-outline-path t)) "Inbox")))

(defun +org-agenda--group ()
  "Return the group of the next action at point.
It is one of `waiting', `focus' (in progress, or priority A),
`reading', `project', `single', `backlog', or `blocked'.  What is being
read is in focus.  In a project, only NEXT tasks are next actions; TODO
tasks are its `backlog'.  A task is `blocked' while it has open subtasks
or an earlier sibling under an ORDERED heading is open.  Neither
`backlog' nor `blocked' is shown, nor what is in a project that is not
active, which is `inactive'.  What is in the inbox is `inbox'."
  (cond ((member (+org-project-status) '("someday" "paused" "done")) 'inactive)
        ((+org-inbox-p) 'inbox)
        ((member (org-get-todo-state) '("WAIT" "WAITING")) 'waiting)
        ((equal (org-get-todo-state) "DOING") 'focus)
        ((org-entry-blocked-p) 'blocked)
        ((and (equal (org-get-todo-state) "TODO")
              (member "project" (org-get-tags)))
         'backlog)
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
           ,(concat (and first (propertize "\nNext Actions" '+org-agenda-if-empty
                                           "Nothing to do: clarify the inbox, or pick a NEXT in a project."))
                    (+org-agenda--subheader header)))
          (org-agenda-block-separator ,(and first ?─))
          ;; Scheduled tasks and near deadlines are in the schedule.
          (org-agenda-todo-ignore-scheduled 'all)
          (org-agenda-todo-ignore-deadlines 'near)
          ;; By the priority of the task, then of its project, keeping
          ;; the order of files.
          (org-agenda-cmp-user-defined #'+org-agenda--cmp-project)
          (org-agenda-sorting-strategy '(priority-down user-defined-up category-keep))
          (org-agenda-skip-function
           '(+org-agenda--skip-unless
             (lambda () (eq (+org-agenda--group) ',group)))))))

;; The weekly review starts with what was done in the last week, by
;; project: the titles of what was done, and how much was cancelled.
(defun +org-review--header (text)
  "Insert TEXT as the header of a block of the review, at the end."
  (goto-char (point-max))
  (unless (bobp)
    (insert "\n" (make-string (window-max-chars-per-line) ?─) "\n\n"))
  (insert (propertize (concat text "\n") 'face 'org-agenda-structure)))

(defun +org-review--file-title (file)
  "Return the title of FILE, which is the current buffer."
  (or (cadr (assoc "TITLE" (org-collect-keywords '("TITLE"))))
      (+org-agenda--denote-title (file-name-nondirectory file))
      (file-name-base file)))

(defun +org-review--closed-recently-p (since &optional until)
  "Return non-nil if the entry at point is done, and was closed after SINCE.
If UNTIL is given, it must also have been closed before it."
  (and (org-entry-is-done-p)
       (when-let* ((closed (org-entry-get nil "CLOSED")))
         (let ((time (org-time-string-to-time closed)))
           (and (time-less-p since time)
                (or (null until) (time-less-p time until)))))))

(defun +org-review--done (file since &optional until)
  "Return what was done in FILE after SINCE, or nil if nothing.
If UNTIL is given, only what was done before it.
It is a list (TITLE MARKER DONE CANCELLED), where DONE is a list of
\(HEADING . MARKER) for the entries that were done, outermost only, and
CANCELLED the number of those that were cancelled."
  (with-current-buffer (org-get-agenda-file-buffer file)
    (org-with-wide-buffer
     (let ((done nil) (cancelled 0))
       (org-map-entries
        (lambda ()
          (when (and (+org-review--closed-recently-p since until)
                     ;; Within something done that week, it is part of it.
                     (not (save-excursion
                            (catch 'found
                              (while (org-up-heading-safe)
                                (when (+org-review--closed-recently-p since until)
                                  (throw 'found t)))))))
            (if (member (org-get-todo-state) '("CANCELLED" "CNCL"))
                (cl-incf cancelled)
              (push (cons (org-link-display-format (org-get-heading t t t t))
                          (point-marker))
                    done))))
        nil 'file)
       (when (or done (> cancelled 0))
         (list (+org-review--file-title file) (copy-marker (point-min))
               (nreverse done) cancelled))))))

(defun +org-review-done (&optional period)
  "Insert what was done in the last 7 days, by file.
For a block of `org-agenda-custom-commands'.  If PERIOD is a cons
\(SINCE . UNTIL), what was done between those times instead."
  (let* ((inhibit-read-only t)
         (period (and (consp period) period))
         (since (or (car period) (time-subtract nil (days-to-time 7))))
         (until (cdr period))
         (files (sort (delq nil (mapcar (lambda (file) (+org-review--done file since until))
                                        (org-agenda-files nil 'ifmode)))
                      (lambda (a b) (> (length (nth 2 a)) (length (nth 2 b)))))))
    (+org-review--header
     (if period
         (format "Done from %s to %s"
                 (format-time-string "%F %a" since)
                 (format-time-string "%F %a" (time-subtract until (days-to-time 1))))
       "Done in the last 7 days"))
    (unless files
      (insert (propertize "  Nothing.\n" 'face 'shadow)))
    (pcase-dolist (`(,title ,marker ,done ,cancelled) files)
      (insert (propertize
               (concat "  " (if done "▸ " "  ") (propertize title 'face 'bold) "  "
                       (propertize
                        (string-join
                         (delq nil (list (and done (format "%d done" (length done)))
                                         (and (> cancelled 0)
                                              (format "%d cancelled" cancelled))))
                         " · ")
                        'face 'shadow))
               'org-marker marker)
              "\n")
      (let ((header (line-beginning-position 0))
            (start (point)))
        (dolist (entry done)
          (insert (propertize (concat "        " (car entry)) 'org-marker (cdr entry))
                  "\n"))
        (when done
          (+org-review--fold header start (point)))))))

;; The titles of what was done are folded under each file; TAB on the
;; line of the file shows or hides them.
(defvar-keymap +org-review-fold-map
  "TAB" #'+org-review-toggle
  "<tab>" #'+org-review-toggle)

(defun +org-review--fold (header start end)
  "Fold the lines from START to END under the line at HEADER."
  (let ((overlay (make-overlay start end)))
    (overlay-put overlay 'invisible t)
    (overlay-put overlay 'evaporate t)
    (add-text-properties header (1- start)
                         (list '+org-review-fold overlay
                               'keymap +org-review-fold-map
                               'help-echo "TAB: show or hide, RET: open"))))

(defun +org-review-toggle ()
  "Show or hide what is folded under the line at point."
  (interactive)
  (when-let* ((overlay (get-text-property (line-beginning-position) '+org-review-fold)))
    (let ((inhibit-read-only t)
          (shown (overlay-get overlay 'invisible)))
      (overlay-put overlay 'invisible (not shown))
      (save-excursion
        (beginning-of-line)
        (when (re-search-forward "[▸▾]" (line-end-position) t)
          (let ((props (text-properties-at (match-beginning 0))))
            (replace-match (if shown "▾" "▸"))
            (set-text-properties (match-beginning 0) (match-end 0) props)))))))

;; The weekly review lists each project with what it has to do next,
;; so that one without a next action, which is not in the agenda, is
;; noticed.
(defconst +org-review-stale-days 14
  "A project with nothing done for longer than this many days is stale.")

(defun +org-review--project (file &optional period)
  "Return a plist describing the project in FILE, or nil if it is none.
With PERIOD, a cons (SINCE . UNTIL), it is described as at UNTIL, from
what was done before then; nil if it was not created yet."
  (with-current-buffer (org-get-agenda-file-buffer file)
    (when (and (member "project" org-file-tags)
               (not (and period
                         (when-let* ((created (+org-review--created file)))
                           (not (time-less-p created (cdr period)))))))
      (org-with-wide-buffer
       (let ((open 0) (next 0) (wait 0) (in-period 0) last since-start)
         (org-map-entries
          (lambda ()
            (let ((state (org-get-todo-state)))
              (cond ((org-entry-is-done-p)
                     (when-let* ((closed (org-entry-get nil "CLOSED")))
                       (let ((time (org-time-string-to-time closed)))
                         (when (and period (not (time-less-p time (car period))))
                           (setq since-start t)
                           (when (time-less-p time (cdr period))
                             (cl-incf in-period)))
                         (when (and (or (null period) (time-less-p time (cdr period)))
                                    (or (null last) (time-less-p last time)))
                           (setq last time)))))
                    (state
                     (cl-incf open)
                     (cond ((member state '("WAIT" "WAITING")) (cl-incf wait))
                           ((and (member state '("NEXT" "DOING"))
                                 (not (org-entry-blocked-p)))
                            (cl-incf next)))))))
          nil 'file)
         (list :title (+org-review--file-title file)
               :status (+org-project-status)
               :marker (copy-marker (point-min))
               :open open :next next :wait wait
               ;; Done in PERIOD, and whether anything was done since it
               ;; started, then or later.
               :in-period in-period :since-start since-start
               ;; Without anything done, since it was created.
               :done (and last t)
               :age (when-let* ((time (or last (+org-review--created file))))
                      ;; Until the end of PERIOD, if it is over.
                      (let ((end (and period (time-less-p (cdr period) nil)
                                      (cdr period))))
                        (floor (/ (float-time (time-subtract end time)) 86400))))))))))

(defun +org-review--created (file)
  "Return when FILE was created, from its Denote identifier, or nil."
  (when (string-match "\\`[0-9]\\{8\\}T[0-9]\\{6\\}" (file-name-nondirectory file))
    (encode-time (iso8601-parse (match-string 0 (file-name-nondirectory file))))))

(defun +org-review--rank (project &optional period)
  "Return how urgently PROJECT needs attention, lowest first.
With PERIOD, it cannot be told whether it was stuck then."
  (let ((age (plist-get project :age)))
    (cond ((and (not period)
                (zerop (+ (plist-get project :next) (plist-get project :wait))))
           0)
          ((or (null age) (> age +org-review-stale-days)) 1)
          (t 2))))

(defun +org-review-projects (&optional period)
  "Insert the projects for the weekly review.
For a block of `org-agenda-custom-commands'.  Those that are not active
are only listed, at the end.  A project is stuck without
an unblocked NEXT or DOING task, or a WAIT one, and stale if nothing was
done in it for `+org-review-stale-days' days.

If PERIOD is a cons (SINCE . UNTIL), the projects are as they were then,
as far as can be told: those created later are left out, and so are
those not active now that had nothing done then or later.  What they
had to do then is not known, so instead of it, what was done then."
  (let* ((inhibit-read-only t)
         (period (and (consp period) period))
         (over (and period (time-less-p (cdr period) nil)))
         (projects (sort (seq-filter
                          (lambda (p) (or (not period)
                                          (equal (plist-get p :status) "active")
                                          (plist-get p :since-start)))
                          (delq nil (mapcar (lambda (file) (+org-review--project file period))
                                            (org-agenda-files nil 'ifmode))))
                        (lambda (a b)
                          (let ((ra (+org-review--rank a period))
                                (rb (+org-review--rank b period)))
                            (if (/= ra rb) (< ra rb)
                              (> (or (plist-get a :age) most-positive-fixnum)
                                 (or (plist-get b :age) most-positive-fixnum))))))))
    (+org-review--header "Projects")
    (unless projects
      (insert (propertize "  None.\n" 'face 'shadow)))
    (dolist (project (if period projects
                       (seq-filter (lambda (p) (equal (plist-get p :status) "active"))
                                   projects)))
      (let* ((rank (+org-review--rank project period))
             (age (plist-get project :age))
             (line
              (concat
               "  "
               (+org-agenda--pad (plist-get project :title) 28) " "
               (propertize (+org-agenda--pad (pcase rank (0 "STUCK") (1 "stale") (_ "")) 6)
                           'face (pcase rank (0 'error) (1 'warning) (_ 'default)))
               " "
               (propertize (if period
                               (format "%3d done then              "
                                       (plist-get project :in-period))
                             (format "%2d next  %2d wait  %3d backlog"
                                     (plist-get project :next) (plist-get project :wait)
                                     (- (plist-get project :open) (plist-get project :next)
                                        (plist-get project :wait))))
                           'face 'shadow)
               "   "
               (propertize (cond ((null age) "nothing done")
                                 ((plist-get project :done)
                                  (format (if over "last done %dd before its end"
                                            "last done %dd ago")
                                          age))
                                 (t (format (if over "created %dd before its end"
                                              "created %dd ago")
                                            age)))
                           'face (if (eq rank 1) 'warning 'shadow)))))
        (insert (propertize line
                            'org-marker (plist-get project :marker)
                            'help-echo "RET: open the project")
                "\n")))
    ;; The others, to decide whether to start them again, or archive them.
    (when-let* ((others (and (not period)
                             (seq-remove (lambda (p) (equal (plist-get p :status) "active"))
                                         projects))))
      (insert (propertize "\n  NOT ACTIVE\n" 'face '(:inherit shadow :weight bold)))
      (dolist (project (sort others :key (lambda (p) (plist-get p :status))))
        (insert (propertize
                 (concat "  " (+org-agenda--pad (plist-get project :title) 28) " "
                         (propertize (plist-get project :status) 'face 'shadow))
                 'org-marker (plist-get project :marker)
                 'help-echo "RET: open the project")
                "\n")))))

;; All habits, due or not, with how consistently they were kept: in the
;; daily view they are only there when due.
(defun +org-habits--streak (dates interval today)
  "Return how many times in a row the habit was done on DATES.
DATES are days, newest first; INTERVAL is the most days allowed between
two times, and it is broken if TODAY is later than that after the last."
  (if (or (null dates) (> (- today (car dates)) interval))
      0
    (let ((count 1))
      (while (and (cdr dates) (<= (- (car dates) (cadr dates)) interval))
        (cl-incf count)
        (setq dates (cdr dates)))
      count)))

(defun +org-habits--collect (file)
  "Return the open habits in FILE as plists, in the order of the file."
  (with-current-buffer (org-get-agenda-file-buffer file)
    (org-with-wide-buffer
     (let (habits)
       (org-map-entries
        (lambda ()
          (when (and (org-is-habit-p) (not (org-entry-is-done-p)))
            ;; Enough of the log for a long streak.
            (when-let* ((habit (ignore-errors
                                 (let ((org-habit-preceding-days 400))
                                   (org-habit-parse-todo)))))
              (let* ((today (org-today))
                     (dates (seq-uniq (sort (copy-sequence (org-habit-done-dates habit))
                                            #'>)))
                     (interval (or (org-habit-deadline-repeat habit)
                                   (org-habit-scheduled-repeat habit))))
                (push (list :title (org-link-display-format (org-get-heading t t t t))
                            :marker (point-marker)
                            :graph (+org-habit--graph habit)
                            :streak (+org-habits--streak dates interval today)
                            :month (seq-count (lambda (d) (> d (- today 30))) dates)
                            :last (and dates (- today (car dates)))
                            :late (> today (org-habit-scheduled habit)))
                      habits)))))
        nil 'file)
       (nreverse habits)))))

(defun +org-review-habits (&rest _)
  "Insert every open habit with its consistency graph and streak.
For a block of `org-agenda-custom-commands'."
  (require 'org-habit)
  (let ((inhibit-read-only t)
        (habits (mapcan #'+org-habits--collect (org-agenda-files nil 'ifmode))))
    (+org-review--header "Habits")
    (unless habits
      (insert (propertize "  None.\n" 'face 'shadow)))
    (dolist (habit habits)
      (let ((last (plist-get habit :last))
            (streak (plist-get habit :streak)))
        (insert (propertize
                 (concat
                  "  " (+org-agenda--pad (plist-get habit :title) 20) " "
                  (plist-get habit :graph) "  "
                  (propertize (format "%3d streak" streak)
                              'face (if (zerop streak) 'warning 'success))
                  (propertize (format "  %2d in 30d  " (plist-get habit :month))
                              'face 'shadow)
                  (propertize (pcase last
                                ('nil "never done")
                                (0 "done today")
                                (1 "done yesterday")
                                (_ (format "done %dd ago" last)))
                              'face (if (plist-get habit :late) 'warning 'shadow)))
                 'org-marker (plist-get habit :marker)
                 'help-echo "RET: open the habit")
                "\n")))))

(defconst +org-agenda-inbox-block
  `(todo ""
         ((org-agenda-overriding-header
           ,(propertize "\nInbox\n" '+org-agenda-if-empty 'hide))
          (org-agenda-block-separator ?─)
          ;; All of it, until clarified.
          (org-agenda-todo-ignore-scheduled nil)
          (org-agenda-todo-ignore-deadlines nil)
          (org-agenda-skip-function
           '(+org-agenda--skip-unless (lambda () (eq (+org-agenda--group) 'inbox))))))
  "A block of the agenda with what is to be clarified in the inbox.")

(defun +org-review--blocks (&optional period)
  "Return the blocks of the weekly review.
Without PERIOD, it is of the last 7 days.  With PERIOD, a cons
\(SINCE . UNTIL), it is of that period, and what comes is what came
after it, if the period is a week; not after a longer one.  The inbox and
what is waited for are as they are now: Org keeps no record of them."
  `((+org-review-done ',period)
    ,+org-agenda-inbox-block
    (+org-review-projects ',period)
    (todo "WAIT|WAITING"
          ((org-agenda-overriding-header "\nWaiting (all)\n")
           (org-agenda-block-separator ?─)
           ;; Also those that are followed up later.
           (org-agenda-todo-ignore-scheduled nil)))
    ,@(unless (and period
                   (> (float-time (time-subtract (cdr period) (car period)))
                      (* 8 86400)))
        `((agenda ""
                  ((org-agenda-overriding-header "\nNext 14 days")
                   (org-agenda-block-separator ?─)
                   (org-agenda-start-day
                    ,(if period (format-time-string "%F" (cdr period)) "+1d"))
                   (org-agenda-span 14)
                   (org-agenda-start-on-weekday nil)
                   (org-habit-show-habits nil)
                   (org-deadline-warning-days 0)))))))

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
                ((org-agenda-overriding-header
                  ,(propertize "\nOverdue & Missed\n" '+org-agenda-if-empty 'hide))
                 (org-agenda-block-separator ?─)
                 (org-agenda-skip-function
                  '(+org-agenda--skip-unless
                    (lambda () (and (not (org-is-habit-p)) (+org-agenda--overdue)))))))
          ,+org-agenda-inbox-block
          ,(+org-agenda--next-actions 'focus "Focus (#A, DOING)" t)
          ,(+org-agenda--next-actions 'waiting "Waiting")
          ,(+org-agenda--next-actions 'project "Projects")
          ,(+org-agenda--next-actions 'single "Single actions")))
        ;; Once a week: are all projects moving, whom to ask about what, and
        ;; what is coming.
        ("w" "Weekly review" ,(+org-review--blocks))
        ;; Every habit, kept or not.
        ("h" "Habits" ((+org-review-habits "")))
        ;; Things to read are not next actions, so they have a view of
        ;; their own.
        ("r" "To read"
         ((todo ""
                ((org-agenda-overriding-header "To Read\n")
                 ;; What is being read first, then by priority.
                 (org-agenda-cmp-user-defined #'+org-agenda--cmp-reading-state)
                 (org-agenda-sorting-strategy
                  '(user-defined-up priority-down category-keep))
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

(defun +org-agenda--empty-after-p (&optional block)
  "Return non-nil if no entry follows the current line before the next
header, or with BLOCK, before the next separator."
  (save-excursion
    (forward-line 1)
    (catch 'done
      (while (not (eobp))
        (cond ((org-get-at-bol 'org-hd-marker) (throw 'done nil))
              ((looking-at-p "─") (throw 'done t))
              ((and (not block) (not (looking-at-p "[ \t]*$"))) (throw 'done t)))
        (forward-line 1))
      t)))

(defun +org-agenda-hide-empty ()
  "Remove the groups of next actions that are empty, then say so under
the headers of empty blocks that have the property `+org-agenda-if-empty'.
If its value is `hide', remove the block instead, with its separator."
  (let ((inhibit-read-only t))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (if (and (get-text-property (point) '+org-agenda-subheader)
                 (not (looking-at-p "[ \t]*$"))
                 (+org-agenda--empty-after-p))
            ;; With the empty line after it, which is before the next.
            (delete-region (point) (progn (forward-line 1)
                                          (when (looking-at-p "[ \t]*$")
                                            (forward-line 1))
                                          (point)))
          (forward-line 1)))
      (goto-char (point-min))
      (while (not (eobp))
        (let ((message (get-text-property (point) '+org-agenda-if-empty)))
          (forward-line 1)
          (when (and message
                     (save-excursion (forward-line -1)
                                     (and (not (looking-at-p "[ \t]*$"))
                                          (+org-agenda--empty-after-p t))))
            (remove-text-properties (line-beginning-position 0) (line-end-position 0)
                                    '(+org-agenda-if-empty nil))
            (if (eq message 'hide)
                (+org-agenda--delete-block)
              (when (looking-at-p "[ \t]*$") (forward-line 1))
              (insert (propertize (concat "  " message "\n") 'face 'shadow)))))))))

(defun +org-agenda--delete-block ()
  "Delete the block whose header is on the line before point.
Its separator before it goes too, or the one after it if it is first."
  (let* ((header (line-beginning-position 0))
         (before (save-excursion
                   (goto-char header)
                   (and (re-search-backward "^─" nil t) (point))))
         (after (save-excursion
                  (if (re-search-forward "^─" nil t)
                      (if before (line-beginning-position) (line-beginning-position 2))
                    (point-max)))))
    (delete-region (or before header) after)
    (goto-char (or before header))))
(add-hook 'org-agenda-finalize-hook #'+org-agenda-hide-empty 90)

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

(defun +org-habit--graph (habit)
  "Return the consistency graph of HABIT, from `org-habit-parse-todo'."
  (let ((moment (time-subtract nil (* 3600 org-extend-today-until))))
    (org-habit-build-graph
     habit
     (time-subtract moment (days-to-time org-habit-preceding-days))
     moment
     (time-add moment (days-to-time org-habit-following-days)))))

(defun +org-agenda--habit-graph ()
  "Return the consistency graph of the habit at point in the agenda, or nil."
  (when-let* ((habit (org-get-at-bol 'org-habit-p)))
    (+org-habit--graph habit)))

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
(setq org-preview-latex-image-directory (no-littering-expand-var-file-name "org/ltxpng"))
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

;; In a project, TODO is the backlog and NEXT the next action; elsewhere
;; both are next actions.  WAIT is for what someone else has to do
;; first; Org asks for a note saying what.  CANCELLED is done, but struck through.
(setq org-todo-keywords
      '((sequence "TODO(t)" "NEXT(n)" "DOING(i)" "WAIT(w@)" "|" "DONE(d)" "CANCELLED(c@)"))
      org-todo-keyword-faces
      '(("DOING" . (:inherit (bold font-lock-function-name-face)))
        ("WAIT" . (:inherit (bold warning)))))

;; A task with open subtasks, or after an open sibling under a heading
;; with the property ORDERED (`C-c C-x o'), is blocked: it cannot be
;; done, and is not among the next actions.  C-u C-u C-u C-c C-t forces
;; it.  `setopt', as the option's setter installs the blocker.
(with-eval-after-load 'org
  (setopt org-enforce-todo-dependencies t))

;; What is waited for is followed up in a week, unless rescheduled.
;; It is then in the schedule, so not among the next actions until then.
(defvar org-state)
(defvar org-last-state)
(defun +org-wait-follow-up ()
  "Schedule a task that starts waiting for a week later, and unschedule it
when it stops.  For `org-after-todo-state-change-hook'."
  (let ((waiting '("WAIT" "WAITING")))
    (cond ((and (member org-state waiting) (not (member org-last-state waiting)))
           (org-schedule nil "+1w"))
          ((and (member org-last-state waiting) (not (member org-state waiting))
                (org-get-scheduled-time (point)))
           (org-schedule '(4))))))
(add-hook 'org-after-todo-state-change-hook #'+org-wait-follow-up)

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
      (lambda () (and (looking-at org-outline-regexp) (looking-back "^\\**" (line-beginning-position)))))


;; Projects.  A project is a file with the tag "project"; its tasks are
;; under the heading "* Tasks", created when needed.
(defun +org-project-files ()
  "Return the project files among the agenda files."
  (seq-filter (lambda (file)
                (with-current-buffer (org-get-agenda-file-buffer file)
                  (member "project" org-file-tags)))
              (org-agenda-files nil 'ifmode)))

(defun +org-read-project (prompt &optional single create)
  "Read a project with PROMPT, by its title, and return its file.
If SINGLE, \"Single actions\" can also be read, for `+org-inbox-file'.
If CREATE, a new title, once confirmed, creates a project with it."
  (let* ((projects (append
                    (and single `(("Single actions" . ,(expand-file-name +org-inbox-file))))
                    (mapcar (lambda (file)
                              (with-current-buffer (org-get-agenda-file-buffer file)
                                (cons (+org-review--file-title file) file)))
                            (+org-project-files))))
         (title (completing-read prompt projects nil (if create 'confirm t))))
    (or (cdr (assoc title projects))
        (if (string-blank-p title)
            (user-error "No project")
          (save-window-excursion (+org-project--create title))))))

(defun +org-project--create (title &optional template)
  "Create a project with TITLE in Projects, visit it, and return its file.
It starts as active and of priority B.  TEMPLATE follows the front
matter; by default it is a \"* Tasks\" heading."
  (let ((denote-templates
         `((project . ,(concat "#+priority: B\n"
                               "#+status: " (car +org-project-statuses) "\n"
                               (or template "#+startup: show2levels\n\n* Tasks\n")))))
        ;; It would be used instead of the directory given.
        (denote-use-directory (expand-file-name "Projects" org-directory)))
    (denote title '("project") 'org denote-use-directory nil 'project)))

(defun +org-project--tasks ()
  "Go to the heading \"* Tasks\" of the current buffer, and return point.
Create it at the end if there is none."
  (widen)
  (goto-char (point-min))
  (if (re-search-forward "^\\* +Tasks\\(?:[ \t]+:.*:\\)?[ \t]*$" nil t)
      (beginning-of-line)
    (goto-char (point-max))
    (unless (bolp) (insert "\n"))
    (insert "\n* Tasks")
    (beginning-of-line))
  (point))

(defun +org-capture-project-target ()
  "Visit the \"* Tasks\" heading of a project that is read.
For `org-capture-templates'."
  (set-buffer (org-capture-target-buffer (+org-read-project "Project: " nil t)))
  (+org-project--tasks))

(defun +org-refile-to-tasks (&optional any)
  "Refile the entry at point, or in the agenda, to the tasks of a project,
or to the single actions under \"* Tasks\" of `+org-inbox-file'.
With ANY, interactively a prefix argument, refile to any heading as Org
does."
  (interactive "P")
  (if any
      (let ((current-prefix-arg nil))
        (call-interactively (if (derived-mode-p 'org-agenda-mode)
                                #'org-agenda-refile
                              #'org-refile)))
    (let* ((file (+org-read-project "Refile to: " t))
           (pos (with-current-buffer (org-get-agenda-file-buffer file)
                  (save-excursion (save-restriction (+org-project--tasks)))))
           (rfloc (list "Tasks" file nil pos)))
      (if (derived-mode-p 'org-agenda-mode)
          (org-agenda-refile nil rfloc)
        (org-refile nil nil rfloc)))))

;; It replaces Org's refile, which is still there with a prefix argument.
(with-eval-after-load 'org
  (keymap-set org-mode-map "C-c C-w" #'+org-refile-to-tasks))
(with-eval-after-load 'org-agenda
  (keymap-set org-agenda-mode-map "C-c C-w" #'+org-refile-to-tasks))

(defun +org-new-project (title)
  "Create a project with TITLE, and start writing its first next action."
  (interactive "sProject title: ")
  (+org-project--create title "#+startup: show2levels\n\n* Tasks\n** NEXT \n")
  (goto-char (point-max))
  (re-search-backward "^\\*\\* NEXT")
  (delete-region (match-end 0) (line-end-position))
  (goto-char (match-end 0))
  (insert " "))

(defun +org-project-set-status (status)
  "Set the status of the project at point, or on the agenda line, to STATUS.
When it is done, offer to move it to Projects/Archive, out of the agenda."
  (interactive
   (list (completing-read "Status: " +org-project-statuses nil t)))
  (let ((marker (and (derived-mode-p 'org-agenda-mode)
                     (or (org-get-at-bol 'org-marker) (user-error "No project here")))))
    (with-current-buffer (if marker (marker-buffer marker) (current-buffer))
      (unless (member "project" org-file-tags)
        (user-error "Not a project"))
      (org-with-wide-buffer
       (goto-char (point-min))
       (if (re-search-forward "^#\\+status:.*$" nil t)
           (replace-match (concat "#+status: " status) t t)
         ;; After the keywords at the top.
         (while (looking-at "^\\(?:#\\+\\|:\\)") (forward-line 1))
         (insert "#+status: " status "\n")))
      (save-buffer)
      (when (and (equal status "done")
                 (y-or-n-p "Move the project to Projects/Archive? "))
        (let ((dir (expand-file-name "Projects/Archive" org-directory)))
          (make-directory dir t)
          (rename-file buffer-file-name (file-name-as-directory dir))
          (set-visited-file-name (expand-file-name (file-name-nondirectory buffer-file-name) dir) t t)))))
  (when (derived-mode-p 'org-agenda-mode)
    (org-agenda-redo)))

;; Capture templates
(setq org-capture-templates
      '(("t" "Task" entry
         (file+headline "~/org/Todo.org" "Inbox")
         "* TODO %?")
        ("l" "Task about what is at point" entry
         (file+headline "~/org/Todo.org" "Inbox")
         "* TODO %?
%a")
        ("r" "Read later" entry
         (file+headline +org-read-file "Inbox")
         "* TODO %?")
        ("p" "Task in a project" entry
         (function +org-capture-project-target)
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
       (when-let* ((value (org-entry-get nil property)))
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
    (if (not k|wsl)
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

(defun +org--goto-or-add-heading (heading &optional sorted)
  "Go to the top-level HEADING, added if there is none.
It is added at the end, or if SORTED, among the headings sorted by their
first word, newest at the top: before the first one that comes earlier."
  (if-let* ((pos (org-find-exact-headline-in-buffer heading)))
      (progn (goto-char pos) (org-fold-show-entry))
    (let ((key (car (split-string heading)))
          before)
      (when sorted
        (goto-char (point-min))
        (while (and (not before) (re-search-forward "^\\* \\(\\S-+\\)" nil t))
          (when (string< (match-string 1) key)
            (setq before (match-beginning 0)))))
      (if before
          (progn (goto-char before)
                 (insert "* " heading "\n\n")
                 (forward-line -2)
                 (end-of-line))
        (goto-char (point-max))
        (insert (if (bolp) "" "\n") "\n* " heading "\n")))))

(defun +org-journal-open (&optional heading)
  "Open today's journal entry, made if there is none, at HEADING if any."
  (denote-journal-new-or-existing-entry)
  (when heading
    (+org--goto-or-add-heading heading)))

;; Weekly.org, Monthly.org, Quarterly.org and Yearly.org have a heading
;; for each period, the newest at the top.  Like denote-journal, M-x
;; +org-weekly, +org-monthly, +org-quarterly and +org-yearly open the
;; one of a day chosen in the calendar.  A summary is often written after
;; its period is over, so the day offered is some days ago: the week of
;; three days ago (on Monday to Wednesday, the last week), the month of
;; ten, the quarter of fifteen and the year of thirty.
(defun +org-period--read-date (prompt days-ago)
  "Read a day with PROMPT in the calendar, offering the day DAYS-AGO."
  (org-read-date nil t nil prompt (time-subtract nil (days-to-time days-ago))))

(defun +org-period-note-open (file heading)
  "Open FILE in `org-directory', at HEADING, added if there is none."
  (let ((path (expand-file-name file org-directory)))
    (find-file path)
    (when (= (buffer-size) 0)
      (insert "#+title: " (file-name-base path) "\n"))
    (+org--goto-or-add-heading heading t)))

(defun +org--midnight (time &optional days)
  "Return midnight of the day DAYS after that of TIME.
Days are counted on the calendar, so that a change of the clock for
summer time between them does not matter."
  (let ((d (decode-time time)))
    (encode-time (list 0 0 0 (+ (nth 3 d) (or days 0)) (nth 4 d) (nth 5 d) nil -1 nil))))

(defun +org-weekly--monday (time)
  "Return the Monday of the week of TIME, at midnight."
  (+org--midnight time (- 1 (string-to-number (format-time-string "%u" time)))))

(defun +org-weekly--heading (time)
  "Return the heading of the week of TIME, like 2026-W51 (12-14 – 12-20)."
  (let* ((monday (+org-weekly--monday time))
         (sunday (+org--midnight monday 6)))
    (format "%s (%s – %s)"
            (format-time-string "%G-W%V" monday)
            (format-time-string "%m-%d" monday)
            (format-time-string "%m-%d" sunday))))

(defun +org-weekly--heading-monday (heading)
  "Return the Monday of the week of HEADING, like 2026-W51 (…), or nil."
  (when (string-match "\\`\\([0-9]\\{4\\}\\)-W\\([0-9]\\{2\\}\\)" heading)
    ;; Week 1 is the one with January 4th in it.
    (let* ((year (string-to-number (match-string 1 heading)))
           (week (string-to-number (match-string 2 heading)))
           (jan4 (encode-time (list 0 0 0 4 1 year nil -1 nil))))
      (+org--midnight (+org-weekly--monday jan4) (* 7 (1- week))))))

(defun +org-weekly (&optional time)
  "Open Weekly.org at the week of TIME, with its review beside.
Interactively, the day is chosen in the calendar."
  (interactive (list (+org-period--read-date "Week of: " 3)))
  (+org-period-note-open
   "Weekly.org"
   (+org-weekly--heading (or time (time-subtract nil (days-to-time 3)))))
  (+org-period-agenda))

;; The review of the period whose summary is read or written is beside
;; it: like C-c a w, but of that week, month, quarter or year.
(defun +org-period--range (heading)
  "Return the period of HEADING as (SINCE . UNTIL), or nil.
HEADING starts like 2026-W51, 2026-12, 2026-Q4 or 2026."
  (cond
   ((string-match "\\`[0-9]\\{4\\}-W[0-9]\\{2\\}" heading)
    (let ((monday (+org-weekly--heading-monday heading)))
      (cons monday (+org--midnight monday 7))))
   ((string-match "\\`\\([0-9]\\{4\\}\\)-\\(?:\\([0-9]\\{2\\}\\)\\|Q\\([1-4]\\)\\)\\_>" heading)
    (let* ((year (string-to-number (match-string 1 heading)))
           (month (if (match-string 2 heading)
                      (string-to-number (match-string 2 heading))
                    (- (* 3 (string-to-number (match-string 3 heading))) 2)))
           (months (if (match-string 2 heading) 1 3)))
      (cons (encode-time (list 0 0 0 1 month year nil -1 nil))
            (encode-time (list 0 0 0 1 (+ month months) year nil -1 nil)))))
   ((string-match "\\`\\([0-9]\\{4\\}\\)\\_>" heading)
    (let ((year (string-to-number (match-string 1 heading))))
      (cons (encode-time (list 0 0 0 1 1 year nil -1 nil))
            (encode-time (list 0 0 0 1 1 (1+ year) nil -1 nil)))))))

(defun +org-period-agenda ()
  "Show the review of the period whose heading point is under.
In Weekly.org, Monthly.org, Quarterly.org or Yearly.org, under a heading
like 2026-W51 (…), 2026-12, 2026-Q4 or 2026, it is of that period;
elsewhere, of the last 7 days, like C-c a w."
  (interactive)
  (let* ((heading (and (derived-mode-p 'org-mode)
                       (save-excursion
                         (and (org-before-first-heading-p) (outline-next-heading))
                         (ignore-errors
                           (org-back-to-heading t)
                           (while (org-up-heading-safe))
                           (org-get-heading t t t t)))))
         (period (and heading (+org-period--range heading))))
    (save-selected-window
      (let ((org-agenda-window-setup 'other-window))
        (if period
            (org-agenda-run-series (concat "Review of " (car (split-string heading)))
                                   (list (+org-review--blocks period)))
          (org-agenda nil "w"))))))

(defalias '+org-weekly-agenda #'+org-period-agenda)

(defun +org-monthly (&optional time)
  "Open Monthly.org at the month of TIME, like 2026-12, with its review beside.
Interactively, the day is chosen in the calendar."
  (interactive (list (+org-period--read-date "Month of: " 10)))
  (+org-period-note-open
   "Monthly.org"
   (format-time-string "%Y-%m" (or time (time-subtract nil (days-to-time 10)))))
  (+org-period-agenda))

(defun +org-quarterly (&optional time)
  "Open Quarterly.org at the quarter of TIME, like 2026-Q4, with its review beside.
Interactively, the day is chosen in the calendar."
  (interactive (list (+org-period--read-date "Quarter of: " 15)))
  (let* ((day (or time (time-subtract nil (days-to-time 15))))
         (month (string-to-number (format-time-string "%m" day))))
    (+org-period-note-open
     "Quarterly.org"
     (format "%s-Q%d" (format-time-string "%Y" day) (1+ (/ (1- month) 3)))))
  (+org-period-agenda))

(defun +org-yearly (&optional time)
  "Open Yearly.org at the year of TIME, like 2026, with its review beside.
Interactively, the day is chosen in the calendar."
  (interactive (list (+org-period--read-date "Year of: " 30)))
  (+org-period-note-open
   "Yearly.org"
   (format-time-string "%Y" (or time (time-subtract nil (days-to-time 30)))))
  (+org-period-agenda))

;; A link like [[launch:anki][Anki]] in a task's heading opens what the
;; task is done in; from the agenda, with C-c C-o on its line.
(defcustom +org-launchers
  '(("journal" . (lambda () (+org-journal-open "今日總結")))
    ("anki" . "'/mnt/d/Program Files/Anki/Anki.exe'")
    ("reading" . (lambda () (org-agenda nil "r")))
    ("weekly" . +org-weekly)
    ("monthly" . +org-monthly)
    ("quarterly" . +org-quarterly)
    ("yearly" . +org-yearly))
  "What a launch: link can open, as an alist of (NAME . ACTION).
ACTION is a function called with no arguments, or a shell command."
  :type '(alist :key-type string
                :value-type (choice function string))
  :group 'org-link)

(defun +org-launch (name &optional _)
  "Run the launcher NAME in `+org-launchers'."
  (let ((action (or (cdr (assoc name +org-launchers))
                    (user-error "No launcher named %s" name))))
    (if (stringp action)
        (start-process-shell-command name nil action)
      (funcall action))))

(with-eval-after-load 'ol
  (org-link-set-parameters
   "launch" :follow #'+org-launch
   :complete (lambda (&optional _)
               (concat "launch:" (completing-read "Launcher: " +org-launchers)))))

(use-package consult-denote
  :after denote
  :config
  ;; Not the subdirectories: they are of no use in `consult-buffer', and
  ;; finding them scans all of `denote-directory' each time.
  (setq consult-denote-buffer-sources '(consult-denote-buffer-source))
  (consult-denote-mode +1))

(use-package denote-explore
  :after denote)


(provide 'prelude-org)
