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
      org-fontify-done-headline t
      org-todo-keyword-faces '(("DOING" . (:inherit (bold font-lock-function-name-face)))))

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

;; Agenda appearance, like that of `lifestream': the time or the days
;; until it is due, a glyph, the title, and dimmed details at the right.
(setq org-agenda-show-all-dates nil     ; only days that have something
      org-agenda-format-date #'+org-agenda-format-date
      org-agenda-day-face-function (lambda (_date) '(bold font-lock-keyword-face))
      org-agenda-prefix-format
      (mapcar (lambda (type)
                ;; "%.0t" shows nothing, but makes Org remove the time from
                ;; the title.
                (cons type "  %(+org-agenda-prefix time extra category)%?.0t"))
              '(agenda todo tags search))
      ;; `+org-agenda-prefix' reads these.
      org-agenda-scheduled-leaders '("◷" "◷-%d")
      org-agenda-deadline-leaders '("⚑" "⚑+%d" "⚑-%d")
      org-agenda-tags-column 62
      org-agenda-block-separator ""
      ;; No lines for hours, only for the current time.
      org-agenda-time-grid '((daily today require-timed) () "" "")
      org-agenda-current-time-string "now ────────")

(defun +org-agenda-format-date (date)
  "Return the heading for DATE, a list (MONTH DAY YEAR)."
  (let* ((day (calendar-absolute-from-gregorian date))
         (time (org-time-from-absolute day))
         (text (format-time-string
                (if (equal (nth 2 date) (nth 5 (decode-time))) "%a %d %b" "%a %d %b %Y")
                time)))
    (pcase (- day (org-today))
      (0 (concat "Today · " text))
      (1 (concat "Tomorrow · " text))
      (-1 (concat "Yesterday · " text))
      (_ text))))

(defun +org-agenda-prefix (time extra category)
  "Return what is shown before the title of an agenda entry.
TIME, EXTRA and CATEGORY are those of `org-agenda-format-item'."
  (pcase-let* ((`(,start ,end) (split-string time "-"))
               (known (string-match "\\`\\([◷⚑]\\)\\([-+][0-9]+\\)?\\'" extra))
               (glyph (cond (known (match-string 1 extra))
                            ;; The time grid has no category.
                            ((equal category "") " ")
                            (t "○")))
               (days (and known (match-string 2 extra)))
               (days (and days (concat days "d")))
               (timed (not (string-empty-p start))))
    (concat (format "%5s  %s " (if timed start (or days "")) glyph)
            (and end (format "–%s " end))
            (and timed days (concat days " "))
            (and (not known) (not (string-empty-p extra))
                 (concat (string-trim extra) " ")))))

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
  "Dim details, show categories at the right, and separate days.
Org calls this for the whole agenda, and for single lines that changed."
  (let ((inhibit-read-only t))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (cond ((org-get-at-bol 'org-hd-marker)
               (+org-agenda-prettify-line))
              ((org-get-at-bol 'org-agenda-date-header)
               (unless (or (bobp) (eq (char-before (1- (point))) ?\n))
                 ;; The point must stay at the heading.
                 (insert-before-markers
                  (apply #'propertize "\n" (text-properties-at (1- (point))))))))
        (forward-line 1)))))
(add-hook 'org-agenda-finalize-hook #'+org-agenda-prettify)

(defun +org-agenda-prettify-line ()
  "Prettify the agenda entry at point."
  (let* ((start (point))
         (end (line-end-position))
         (title (text-property-any start end 'org-heading t))
         (category (org-get-at-bol 'org-category)))
    (when title
      (put-text-property start title 'face 'shadow)
      (save-excursion
        (when (re-search-forward "[◷⚑]" title t)
          (put-text-property (1- (point)) (point) 'face
                             (if (eq (char-before) ?⚑) 'error 'success)))))
    (unless (or (member category '(nil ""))
                (text-property-any start end '+org-agenda-category t))
      (save-excursion
        (goto-char end)
        (let ((properties (text-properties-at start)))
          (insert (apply #'propertize
                         (concat (make-string (max 2 (- 62 (current-column))) ?\s)
                                 category)
                         (append '(face shadow +org-agenda-category t)
                                 (org-plist-delete properties 'face)))))))))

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

(setq org-todo-keywords
      '((sequence "TODO" "DOING" "|" "DONE")))
(font-lock-add-keywords 'org-mode
                        '(("^\\*+ \\(CANCELLED +.*\\)$"
                           1 '(:strike-through t) prepend)))

;; (org) Speed Keys
(setq org-use-speed-commands
      (lambda () (and (looking-at org-outline-regexp) (looking-back "^\\**"))))


;; Capture templates
(setq org-capture-templates
      '(("t" "Task"
         entry
         (file+headline "~/org/Todo.org" "Inbox")
         "* TODO %?
%a")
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
