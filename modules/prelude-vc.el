;;; -*- lexical-binding: t; -*-

(setq vc-dir-save-some-buffers-on-revert t)
(setq vc-find-revision-no-save t)
(setq vc-follow-symlinks t)
(setq vc-use-incoming-outgoing-prefixes t)
(setq vc-dir-simple-unmark-all-files t)

(with-eval-after-load 'diff-mode
  (keymap-unset diff-mode-map "M-o"))

(with-eval-after-load 'ediff
  (setq ediff-split-window-function #'split-window-horizontally))

(use-package magit
  :defer t
  :iload (magit-base magit-git magit-mode magit-process magit-status magit-submodule magit)
  :bind (("C-x g" . magit-status))
  :custom
  (magit-clone-set-remote.pushDefault t)
  (magit-clone-default-directory (expand-file-name (expand-file-name "src/Clone/" (getenv "HOME"))))
  (magit-refresh-status-buffer nil)
  (magit-display-buffer 'display-buffer) ;; I've done my own customization
  :bind (("C-c g" . magit-file-dispatch))
  :hook ((magit-status-mode magit-diff-mode) . buffer-disable-undo)
  :config
  (magit-wip-mode 1)
  (when k|mac
    (setq magit-git-executable "/usr/local/bin/git"))
  (setq magit-tramp-pipe-stty-settings 'pty))

;; Magit appearance
(defun +magit-mix (foreground background)
  "Return the color of BACKGROUND with a third of FOREGROUND, or nil.
Both are faces' colors."
  (let ((a (and (stringp foreground) (color-values-from-color-spec foreground)))
        (b (and (stringp background) (color-values-from-color-spec background))))
    (when (and a b)
      (apply #'format "#%02x%02x%02x"
             (cl-mapcar (lambda (x y) (/ (+ x y y) 3 256)) a b)))))

(defun +magit-set-faces (&rest _)
  "Make headings like those of `lifestream', and changed words stand out."
  (when (facep 'magit-section-heading)
    (set-face-attribute 'magit-section-heading nil :foreground 'unspecified
                        :weight 'unspecified
                        :inherit '(bold font-lock-keyword-face))
    (set-face-attribute 'magit-section-child-count nil :inherit 'shadow))
  (when (facep 'magit-diff-added)
    (pcase-dolist (`(,refined . ,face) '((diff-refine-added . magit-diff-added)
                                         (diff-refine-removed . magit-diff-removed)))
      (when-let* ((color (+magit-mix (face-attribute face :foreground nil t)
                                     (face-attribute face :background nil t))))
        (set-face-attribute refined nil :background color)))))

(defvar +magit-file-status
  '(("modified" "●" warning) ("new file" "+" success) ("deleted" "−" error)
    ("renamed" "→" font-lock-function-name-face)
    ("copied" "→" font-lock-function-name-face)
    ("typechange" "●" warning) ("unmerged" "‼" error))
  "Symbols and faces for the states of files.")

(defun +magit-format-file (_kind file face &optional status orig)
  "Return FILE with a symbol for STATUS, an icon, and the directory dimmed.
FACE is for the name of the file, which was ORIG before it was renamed."
  (let* ((known (cdr (assoc status +magit-file-status)))
         (path (directory-file-name file))
         (dir (file-name-directory path))
         (icon (ignore-errors (if (directory-name-p file)
                                  (nerd-icons-icon-for-dir path)
                                (nerd-icons-icon-for-file path)))))
    (concat (cond (known (propertize (concat (car known) " ") 'font-lock-face (cadr known)))
                  (status (propertize (concat status " ") 'font-lock-face 'shadow)))
            (and (stringp icon)
                 (propertize (concat (substring-no-properties icon) " ")
                             'font-lock-face (or (get-text-property 0 'face icon) 'shadow)))
            (and orig (propertize (concat orig " → ") 'font-lock-face 'shadow))
            (and dir (propertize dir 'font-lock-face 'shadow))
            (propertize (substring file (length dir)) 'font-lock-face face))))

(defvar +magit-lazy-diffs t
  "Whether to process the diffs of folded files in the status buffer later.")

(defun +magit-wash-hunk (wash &rest args)
  "Call WASH with ARGS, and show the line number in place of the ranges.
If the file is folded in a status buffer, keep the text of its hunks
for when it is unfolded, instead."
  (let ((section magit-insert-section--current)
        (start (point)))
    (if (and +magit-lazy-diffs
             (derived-mode-p 'magit-status-mode)
             (magit-file-section-p section)
             (oref section hidden)
             (not (oref section washer))
             (looking-at-p "@@ "))
        (progn
          ;; Everything until the next file.
          (while (and (not (eobp)) (looking-at-p "[-+ @\\\\]"))
            (unless (re-search-forward "^[^-+ @\\\\]" nil t)
              (goto-char (point-max)))
            (unless (eobp) (goto-char (pos-bol))))
          (let ((text (delete-and-extract-region start (point))))
            (oset section washer
                  (lambda () (+magit-insert-hunks section text))))
          nil)
      (prog1 (apply wash args)
        (+magit-number-lines start (point))
        (save-excursion
          (goto-char start)
          (when (looking-at "@@ -[0-9,]+ \\+\\([0-9]+\\)[0-9,]* @@")
            ;; The text stays, as Magit makes patches of it.
            (put-text-property start (match-end 0) 'display
                               (format " %s " (match-string 1)))))))))

(defun +magit-number-lines (start end)
  "Show line numbers for the hunk from START to END.
These are numbers in the new version, and for removed lines in the old."
  (save-excursion
    (goto-char start)
    (when (looking-at "@@ -\\([0-9]+\\)[0-9,]* \\+\\([0-9]+\\)")
      (let ((old (string-to-number (match-string 1)))
            (new (string-to-number (match-string 2))))
        (forward-line)
        (while (< (point) end)
          (let* ((type (char-after))
                 (number (pcase type
                           (?- (prog1 old (setq old (1+ old))))
                           (?\\ nil)
                           (_ (prog1 new
                                (unless (eq type ?+) (setq old (1+ old)))
                                (setq new (1+ new)))))))
            (unless (eolp)
              ;; See also `+magit-hide-display'.
              (put-text-property
               (point) (1+ (point)) 'display
               (concat (propertize (if number (format "%5d " number) "      ")
                                   'face (pcase type (?- 'error) (?+ 'success) (_ 'shadow)))
                       (char-to-string type)))))
          (forward-line))))))
;; This runs for every line of a diff.
(unless (compiled-function-p (symbol-function '+magit-number-lines))
  (byte-compile '+magit-number-lines))

(defun +magit-insert-hunks (section text)
  "Insert the hunks in TEXT as the body of SECTION."
  (let ((lineage (magit-section-lineage section t))
        (+magit-lazy-diffs nil)
        (start (point)))
    (dolist (parent lineage)
      (set-marker-insertion-type (oref parent end) t))
    (insert text)
    (save-restriction
      (narrow-to-region start (point))
      (goto-char start)
      (magit-wash-sequence #'magit-diff-wash-hunk)
      (goto-char (point-max)))
    (dolist (parent lineage)
      (set-marker-insertion-type (oref parent end) nil))
    (magit-section--set-section-properties section)
    (magit-section-maybe-remove-heading-map section)
    (magit-section-maybe-remove-visibility-indicator section)))

(defun +magit-hide-display (section)
  "Hide the line numbers at the start of the folded SECTION, too.
Emacs shows `display' properties where hidden text starts."
  (when-let* ((start (oref section content)))
    (dolist (overlay (overlays-at start))
      (when (and (overlay-get overlay 'invisible)
                 (= (overlay-start overlay) start))
        (overlay-put overlay 'display "")))))

(defun +magit-load-diffs (sections)
  "Process the diffs of SECTIONS now, as a command needs their text."
  (dolist (section sections sections)
    (when (and (magit-file-section-p section) (oref section washer))
      (magit-section--opportunistic-wash section))))

(defun +magit-dim-labels (insert &rest args)
  "Call INSERT with ARGS, and dim the labels of the headers it inserts."
  (let ((start (point)))
    (prog1 (apply insert args)
      (save-excursion
        (let ((end (point)))
          (goto-char start)
          (while (re-search-forward "^[A-Z][A-Za-z]+: +" end t)
            (put-text-property (match-beginning 0) (match-end 0)
                               'font-lock-face 'shadow)))))))

(with-eval-after-load 'magit-diff
  (setq magit-diff-refine-hunk t        ; only the selected hunk, to be fast
        magit-format-file-function #'+magit-format-file)
  (advice-add 'magit-diff-wash-hunk :around #'+magit-wash-hunk)
  (advice-add 'magit-section-hide :after #'+magit-hide-display)
  (+magit-set-faces))
(with-eval-after-load 'magit-apply
  (advice-add 'magit-apply--get-diffs :filter-return #'+magit-load-diffs))
(with-eval-after-load 'magit-status
  ;; Ages of commits at the right.
  (setq magit-status-margin '(t age-abbreviated magit-log-margin-width nil 18))
  (advice-add 'magit-insert-status-headers :around #'+magit-dim-labels))
(with-eval-after-load 'magit-log
  ;; Authors and short ages at the right, as in the status buffer.
  (setq magit-log-margin '(t age-abbreviated magit-log-margin-width t 18)))
(with-eval-after-load 'magit-diff
  ;; Author:, CommitDate:... of a commit.
  (advice-add 'magit-insert-revision-headers :around #'+magit-dim-labels))
(add-hook 'enable-theme-functions #'+magit-set-faces)

;; `;' writes a note on a diff, `M-;' lists them, `C-c ;' sends all to a coding agent.
;; It works in Magit, which loads `diff-mode', and in the diffs of VC.
(use-package diff-notes
  :ensure nil
  :after diff-mode
  :init (setq diff-notes-save-file (no-littering-expand-var-file-name "diff-notes.eld"))
  :config (diff-notes-mode 1))

(use-package forge
  :after magit
  :config
  (setq forge-owned-accounts '(("ksqsf" . (remote-name "personal")))))

(defun github-parse-remote-url (remote)
  "Parse a git remote hosted on github to a (user,repo) pair.

This function returns nil if it cannot parse REMOTE."
  (let ((ssh-regexp "git@github\\.com:\\(.*\\)/\\(.*\\)\\.git")
        (https-regexp "https://github.com/\\(.*\\)/\\(.*\\)\\.git"))
    (let ((maybe-ssh (string-match ssh-regexp remote)))
      (if maybe-ssh
          (cons (match-string-no-properties 1 remote) (match-string-no-properties 2 remote))
        (let ((maybe-https (string-match https-regexp remote)))
          (if maybe-https
              (cons (match-string-no-properties 1 remote) (match-string-no-properties 2 remote))
            nil))))))

(defun github-copy-reference-url-at-point ()
  "Copy a link to the current line on the GitHub Web interface."
  (interactive)
  (require 'magit)
  (save-buffer)
  (let* ((remote (or (magit-get-remote)
                     (magit-get-upstream-remote)
                     (magit-get-remote "main")
                     (magit-get-remote "master")
                     (error "Unknown remote!")))
         (remote-url (magit-git-str "remote" "get-url" remote))
         (commit (magit-rev-parse "--short" "HEAD"))
         (user/repo (github-parse-remote-url remote-url))
         (relative-path (file-relative-name buffer-file-name (vc-git-root buffer-file-name)))
         (locator (if (use-region-p)
                      (format "L%d,L%d" (line-number-at-pos (use-region-beginning)) (line-number-at-pos (use-region-end)))
                    (format "L%d" (line-number-at-pos))))
         (url (format "https://github.com/%s/%s/blob/%s/%s#%s" (car user/repo) (cdr user/repo) commit relative-path locator)))
    (kill-new url)
    (message "%s" url)))

;; Inspired by https://twitter.com/samcraigjohnson/status/1747412804112703734
(defun open-github-pullreq ()
  "Visit the github pr creation link."
  (interactive)
  (magit-process-buffer)
  (goto-char (point-max))
  (re-search-backward "https://github.com/[^ ]+pull[^ ]")
  (let ((url (buffer-substring (point) (pos-eol))))
    (browse-url (s-trim url))))

(defun open-gitlab-mergereq ()
  (interactive)
  (magit-process-buffer)
  (goto-char (point-max))
  (re-search-backward "https://[^ ]+/merge_requests/[^ ]+")
  (let ((url (buffer-substring (point) (pos-eol))))
    (browse-url (s-trim url))))

(use-package remoto
  :vc (:fetcher github :repo "agzam/remoto.el"))

(provide 'prelude-vc)
