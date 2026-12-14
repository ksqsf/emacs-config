;;; lifestream-git.el --- Git commits for Lifestream  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  ksqsf

;; Author: ksqsf <i@ksqsf.moe>
;; Keywords: convenience, vc

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; `lifestream-git-mode' shows your commits in the repositories that you
;; worked in recently.  They are read from Git each time and not stored, so
;; it does not matter how they were made.

;;; Code:

(require 'lifestream)

(declare-function magit-show-commit "magit-diff" (rev &optional args files module))

(defcustom lifestream-git-author 'user
  "Whose commits to show.
The symbol `user' means the one that Git is configured for in each
repository."
  :group 'lifestream
  :type '(choice (const :tag "Yours" user)
                 (const :tag "Everyone's" nil)
                 (string :tag "Part of author name or email")))

(defcustom lifestream-git-all-branches nil
  "Whether to show the commits of all local branches.
If nil, show only those of the branch that is checked out.  Other branches
often hold old versions of commits that were rebased."
  :group 'lifestream
  :type 'boolean)

(defcustom lifestream-git-days 365
  "Show commits made at most this many days before the time shown.
In large repositories, looking further for your commits takes long."
  :group 'lifestream
  :type 'natnum)

(defun lifestream-git--call (root &rest args)
  "Return the output of Git called with ARGS in ROOT, or nil if it fails."
  (with-temp-buffer
    (let ((default-directory root)
          (coding-system-for-read 'utf-8))
      (and (eql 0 (apply #'call-process "git" nil '(t nil) nil args))
           (buffer-string)))))

(defun lifestream-git--roots (directory)
  "Return the repositories worked in recently, only those in DIRECTORY if set."
  (let (roots)
    (dolist (dir (append (and directory (list directory))
                         (lifestream-recent-directories)))
      (when-let* ((root (locate-dominating-file dir ".git"))
                  (root (file-name-as-directory (expand-file-name root)))
                  ((or (not directory) (string-prefix-p directory root))))
        (cl-pushnew root roots :test #'equal)))
    (nreverse roots)))

(defun lifestream-git--arguments (root end format &rest options)
  "Return arguments for Git to list the commits in ROOT before time END.
FORMAT is for each commit; they are separated by null characters.  OPTIONS
are more options for \"git log\"."
  (let ((author (if (eq lifestream-git-author 'user)
                    (when-let* ((email (lifestream-git--call
                                        root "config" "user.email")))
                      (format "<%s>" (string-trim email)))
                  lifestream-git-author)))
    `("--no-pager" "log" "HEAD"
      ,@(and lifestream-git-all-branches '("--branches"))
      "--no-merges" "--no-show-signature" "--no-color" "-z"
      ,(concat "--format=" format)
      ,(format "--until=@%d" end)
      ,(format "--since=@%d" (max 0 (- end (* lifestream-git-days 86400))))
      "--fixed-strings"
      ,@(and author (list (concat "--author=" author)))
      ,@options
      "--")))

(defun lifestream-git--log (root end limit)
  "Return at most LIMIT commits in ROOT before time END."
  (let ((output (apply #'lifestream-git--call root
                       (lifestream-git--arguments
                        root end "%H %ct %s" (format "--max-count=%d" limit)))))
    (cl-loop for line in (split-string (or output "") "\0" t)
             when (string-match "\\`\\([^ ]+\\) \\([0-9]+\\) \\(.*\\)" line)
             collect (list :id (match-string 1 line)
                           :time (float (string-to-number (match-string 2 line)))
                           :title (match-string 3 line)
                           :file root))))

(declare-function lifestream-search-find "lifestream-search"
                  (word text &optional start))
(declare-function lifestream-search-match-p "lifestream-search" (words text))

(defun lifestream-git--search (words directory)
  "Return jobs that search commit messages in DIRECTORY for WORDS."
  (when (executable-find "git")
    (mapcar
     (lambda (root)
       (cons `("git" "-C" ,root
               ,@(apply #'lifestream-git--arguments root (float-time)
                        "%H %ct %s%n%b" "--all-match"
                        ;; `lifestream-git--found' checks the case.
                        "--regexp-ignore-case"
                        (mapcar (lambda (word) (concat "--grep=" word)) words)))
             (lambda () (lifestream-git--found root words))))
     ;; Git fails in repositories without commits.
     (cl-remove-if-not (lambda (root)
                         (lifestream-git--call
                          root "rev-parse" "--quiet" "--verify" "HEAD"))
                       (lifestream-git--roots directory)))))

(defun lifestream-git--found (root words)
  "Return the commits of ROOT in the current buffer, with lines with WORDS."
  (cl-loop
   for commit in (split-string (buffer-string) "\0" t)
   when (and (string-match "\\`\\([^ ]+\\) \\([0-9]+\\) \\(.*\\)" commit)
             (lifestream-search-match-p
              words (substring commit (match-beginning 3))))
   collect (cons (list :id (match-string 1 commit)
                       :time (float (string-to-number (match-string 2 commit)))
                       :title (match-string 3 commit)
                       :file root)
                 ;; The title is shown anyway.
                 (cl-loop for line in (cdr (split-string commit "\n" t))
                          when (cl-some (lambda (word)
                                          (lifestream-search-find word line))
                                        words)
                          collect (cons "" line)))))

(defun lifestream-git--past (end limit directory)
  "Return the last LIMIT commits before END, in DIRECTORY if non-nil."
  (when (executable-find "git")
    ;; Worktrees share their commits.
    (cl-delete-duplicates
     (cl-loop for root in (lifestream-git--roots directory)
              append (lifestream-git--log root end limit))
     :key (lambda (document) (plist-get document :id))
     :test #'equal :from-end t)))

(defun lifestream-git--open (commit root)
  "Show COMMIT of the repository ROOT, with Magit if possible."
  (let ((default-directory root))
    (if (require 'magit nil t)
        (progn (magit-show-commit commit) t)
      (with-current-buffer (get-buffer-create "*lifestream commit*")
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (or (lifestream-git--call root "--no-pager" "show" "--no-color"
                                            commit "--")
                      (user-error "No such commit: %s" commit))))
        (goto-char (point-min))
        (diff-mode)
        (setq default-directory root
              buffer-read-only t)
        (current-buffer)))))

;;;###autoload (autoload 'lifestream-git-mode "lifestream-git" nil t)
(lifestream-defprovider git
  "Show Git commits in Lifestream."
  :kind "commit"
  :glyph "◆"
  :past #'lifestream-git--past
  :search #'lifestream-git--search
  :open #'lifestream-git--open)

(provide 'lifestream-git)
;;; lifestream-git.el ends here
