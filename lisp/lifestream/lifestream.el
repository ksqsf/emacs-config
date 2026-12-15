;;; lifestream.el --- A time-ordered stream of what you work on  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  ksqsf

;; Author: ksqsf <i@ksqsf.moe>
;; Keywords: convenience, files
;; Package-Requires: ((emacs "29.1"))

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

;; Inspired by E. Freeman and D. Gelernter, "Lifestreams: A Storage
;; Model for Personal Data" (1996).
;;
;; `lifestream-mode' records which files you read and save.  `lifestream'
;; shows them as one stream, newest first, each document appearing once at
;; its latest activity.
;;
;; Lifestream is only an index: it never creates, moves or copies your
;; files, and it stores no file contents.  The database is an append-only
;; log of events, plus one row per document.
;;
;; Providers add more than files.  Choose them with `lifestream-providers',
;; or use their minor modes.  These are included:
;;
;; - `lifestream-denote-mode' tracks Denote notes by identifier.
;; - `lifestream-terminal-mode' adds terminals, and agents run in them.
;; - `lifestream-agent-shell-mode' adds agent-shell sessions.
;; - `lifestream-gnus-mode' adds mail and news read or sent with Gnus.
;; - `lifestream-mu4e-mode' and `lifestream-notmuch-mode' do so for mail in
;;   those programs.
;; - `lifestream-git-mode' shows your commits.
;; - `lifestream-elfeed-mode' adds feed entries.
;; - `lifestream-eww-mode' adds web pages.
;; - `lifestream-bangumi-mode' adds what you read on Bangumi.
;; - `lifestream-org-mode' adds Org tasks done, clocked and captured.
;; - `lifestream-org-agenda-mode' shows your agenda as the future.
;;
;; To write another one, see `lifestream-defprovider'.
;;
;; `lifestream-snooze' puts a document into the future, as a reminder: it
;; comes back to the top of the stream at that time.  Org tasks are
;; scheduled in their files.
;;
;; If you use Consult, `consult-buffer' offers recent documents, too; see
;; `lifestream-consult-buffer'.
;;
;; In the stream, `/' narrows it; see `lifestream-filter'.  A narrowed stream
;; can be saved, as a bookmark.  `a' shows what else was going on around the
;; time of a document, `h' its history, and `S' summarizes the stream.  `G'
;; searches in the contents of files, commits, agent sessions and mail.
;; `lifestream-worklog' inserts what you did on a day into an Org buffer.
;;
;; This file records, and defines what providers need; lifestream-view.el
;; has the commands to look at the stream.
;;
;; Recording only pushes onto a queue.  Documents are described and
;; written to the database in batches, when Emacs is idle.

;;; Code:

(require 'cl-lib)
(require 'project)
(require 'sqlite)
(require 'subr-x)

;;;; Options

(defgroup lifestream nil
  "A time-ordered stream of what you work on."
  :group 'convenience
  :prefix "lifestream-")

(defcustom lifestream-database-file
  (locate-user-emacs-file "var/lifestream.sqlite")
  "File holding the lifestream database."
  :type 'file)

(defconst lifestream--included-providers
  '(denote terminal agent-shell git gnus mu4e notmuch elfeed eww bangumi org
    org-agenda)
  "Names of the providers that come with Lifestream.")

(defcustom lifestream-providers nil
  "Providers that `lifestream-mode' turns on and off with itself.
The value is a list of names, or t for all that come with Lifestream.  The
provider called NAME is loaded from the library `lifestream-NAME', unless
it is already defined.  Packages that you do not use do no harm here.
Changes take effect when you turn on `lifestream-mode'."
  :type `(choice (const :tag "All included" t)
                 (set :tag "Some included"
                      ,@(mapcar (lambda (name) `(const ,name))
                                lifestream--included-providers))
                 (repeat :tag "Other" symbol)))

(defcustom lifestream-record-visits t
  "Whether to record reading files, and not only saving them.
If a function, it is called in the visited buffer with its file name, or
the document's :file if it visits none, and the visit is recorded if it
returns non-nil."
  :type '(choice (const :tag "Record all visits" t)
                 (const :tag "Record saves only" nil)
                 (function :tag "Predicate")))

(defcustom lifestream-visit-delay 5
  "Seconds a file must stay in the selected window to count as a visit.
This ignores previews, files you pass through, and files that Lisp code
opens without showing them."
  :type 'number)

(defcustom lifestream-visit-interval (* 30 60)
  "Minimum seconds between two recorded visits to the same document.
Any other activity counts as a visit for this purpose."
  :type 'number)

(defcustom lifestream-show-visits 'dim
  "How `lifestream' initially shows documents that were only visited."
  :type '(choice (const :tag "Dimmed" dim)
                 (const :tag "Like other documents" t)
                 (const :tag "Hidden" nil)))

(defcustom lifestream-exclude
  (list "\\.\\(?:gpg\\|age\\|elc\\)\\'"
        "/\\.?\\(?:authinfo\\|netrc\\)\\'"
        "/\\.git/")
  "Files never to record.
Each element is a regexp matched against the absolute file name (for
mail, the group name), or a
function called with it that returns non-nil to exclude the file.
Remote files, and files in `temporary-file-directory', are never
recorded."
  :type '(repeat (choice regexp function)))

(defcustom lifestream-auto-refresh t
  "Whether streams that are visible are kept up to date.
They are redrawn when something new was recorded, and every
`lifestream-auto-refresh-seconds' if a provider lists something new.
Streams of the past are left alone."
  :type 'boolean)

(defcustom lifestream-auto-refresh-seconds 30
  "How often to look for new documents that are not recorded by Emacs.
These are commits, for example.  It takes effect in new streams."
  :type 'natnum)

(defcustom lifestream-page-size 200
  "Number of documents `lifestream' shows at a time."
  :type 'natnum)

(defcustom lifestream-future-days 14
  "Number of days after today for which `lifestream' shows the future.
If nil, do not show the future until you ask for it.
The future comes from providers such as `lifestream-org-agenda-mode'."
  :type '(choice natnum (const :tag "Hide the future" nil)))

(defcustom lifestream-around-minutes 60
  "Minutes before and after a document that `lifestream-around' shows."
  :type 'natnum)

(defcustom lifestream-snooze-hour 9
  "Hour of the day when snoozed documents come back, if you give no time."
  :type '(integer :tag "Hour"))

(defcustom lifestream-kind-glyphs '(("agent" . "✦") ("done" . "✔"))
  "Alist from kinds of documents to the string that marks them.
This overrides the glyphs of providers.  Documents without any glyph are
marked as edited or read."
  :type '(alist :key-type string :value-type string))

(defcustom lifestream-agent-titles t
  "Whether to show and store the names of the sessions of coding agents.
Names make sessions easy to tell apart, but unless you chose them, they
are usually made from your conversation.  If nil, or for sessions without
a name, show the start of the session ID instead."
  :type 'boolean)

(defface lifestream-day '((t :inherit (bold font-lock-keyword-face)))
  "Face for day headings.")

(defface lifestream-visit '((t :inherit shadow))
  "Face for documents that were only read.")

(defface lifestream-overdue '((t :inherit warning))
  "Face for documents that are overdue.")

(defface lifestream-detail '((t :inherit shadow))
  "Face for times, counts and locations.")

;;;; Providers

(cl-defstruct (lifestream-provider
               (:constructor lifestream--make-provider)
               (:copier nil))
  "A source of documents.  See `lifestream-defprovider'."
  name kind glyph describe-buffer describe-file events past future open locate link
  snooze search enable disable timer)

(defvar lifestream--providers nil
  "List of all defined providers, enabled or not.")

(defvar lifestream-mode)
(defvar lifestream-paused)

;;;###autoload
(defmacro lifestream-defprovider (name docstring &rest properties)
  "Define a source of documents for Lifestream, called NAME.
This defines the global minor mode `lifestream-NAME-mode', documented by
DOCSTRING, which turns the provider on and off.

Providers describe documents as plists:

  :id     string that identifies the document among those of this
          provider; it should survive renaming and restarting Emacs
  :title  string to show; defaults to :id
  :file   where the document is, normally the absolute name of a file, or
          of a directory with a trailing slash; defaults to
          `default-directory'
  :kind   string; defaults to the :kind of the provider

PROPERTIES are the following keywords and values, all optional.  Values
are evaluated.  Where a function describes a document, it may return nil
if there is none.  Errors in functions that run in the background are
only reported as messages.

  :kind             string, the usual sort of document; defaults to NAME
  :glyph            string that marks documents of this provider; see also
                    `lifestream-kind-glyphs'
  :events           list of elements (HOOK ACTION FUNCTION), see below
  :describe-buffer  function without arguments to describe the current
                    buffer, which visits no file; this records visits
  :describe-file    function to describe a file that was visited or saved;
                    it is called with the file name, and :file is ignored
  :past             function to list past documents, see below
  :future           function to list upcoming documents, see below
  :open             function called with the :id and :file of a document to
                    open it; it returns a buffer or marker to display, t
                    if it displayed one itself, or nil to visit :file
  :locate           function called with the :id of a document whose file
                    is gone, returning the new file name or nil
  :link             function called with the :id and :file of a document,
                    returning the target of an Org link to it, or nil;
                    without it, links are of type \"lifestream\" and work
                    if the :id is a string
  :snooze           function for `lifestream-snooze', see below
  :search           function for `lifestream-search', see below
  :enable, :disable functions without arguments, for anything else

While the provider is on, each FUNCTION in :events runs on HOOK, with the
arguments of HOOK, and describes the document that ACTION happened to.
HOOK must be a variable that some package defines; it need not be loaded.
ACTION is a string.  It can also be the symbol `visit': then FUNCTION
runs without arguments in the buffer of the selected window,
`lifestream-visit-delay' seconds after the last time HOOK ran, and
describes what is being looked at.

For events that are not hooks, call `lifestream-record'.

The :future function is called with two times, as floats, and returns the
documents between them, in any order.  They need these properties too:

  :time     when it will happen, as a float
  :all-day  non-nil if only the day of :time matters
  :overdue  non-nil if :time has passed, but the document still needs
            attention; :time may then be before the first time

They are shown but never stored, so their :id can be any object.

The :past function is for sources that keep a history of their own, so
that Lifestream need not.  It is called with a time, a number and a
directory, and returns at least that many of the latest documents before
the time, if there are so many.  If the directory is non-nil, only those
in it are wanted.  They need :time, and are not stored either.  If
:recorded is non-nil, the provider may also have recorded events of the
same document, with the same :id; then both are shown as one.

The :snooze function is for documents that can have a date of their own.
It is called with the :id, :file and :kind of a document, the time when it
is to come back, and whether only the day matters.  It returns t if
the :future function will show the document then, nil if it did nothing,
so that Lifestream stores a reminder, or `remind' if it set the date, but a
reminder is needed as well.

The :search function is for documents with contents other than a file.
It is called with a list of words and a directory or nil, as for :past,
and returns a list of elements (COMMAND . PARSE).  COMMAND is a list of a
program and its arguments, to be run in the background; see also
`lifestream-search-grep'.  Then PARSE is called without arguments in a
buffer with the output.  It returns a list of elements
\(DOCUMENT . MATCHES), where DOCUMENT is as for :past, and MATCHES are
conses of a short label and the text that matched; there may be none.  If
the program fails when it finds nothing, PARSE returns t in that case.

For example, this records the pages you read in EWW:

  (lifestream-defprovider eww
    \"Add web pages to Lifestream.\"
    :kind \"web\"
    :glyph \"◍\"
    :events \\='((eww-after-render-hook visit my-describe-page))
    :open (lambda (url _file) (eww url) t))

  (defun my-describe-page ()
    (when (derived-mode-p \\='eww-mode)
      (list :id (plist-get eww-data :url)
            :title (plist-get eww-data :title))))"
  (declare (indent 1) (doc-string 2))
  (let ((mode (lifestream--provider-mode name)))
    `(progn
       (define-minor-mode ,mode
         ,docstring
         :global t
         :group 'lifestream
         (lifestream--toggle-provider ',name ,mode))
       (lifestream--register-provider
        (lifestream--make-provider :name ',name ,@properties)))))

(eval-and-compile
  (defun lifestream--provider-mode (name)
    "Return the symbol of the minor mode of the provider called NAME."
    (intern (format "lifestream-%s-mode" name))))

(defun lifestream--provider (name)
  "Return the provider called NAME, a symbol or string, or nil."
  (cl-find name lifestream--providers
           :key #'lifestream-provider-name :test #'string=))

(defun lifestream--provider-enabled-p (provider)
  "Return non-nil if PROVIDER is turned on."
  (let ((mode (lifestream--provider-mode (lifestream-provider-name provider))))
    (and (boundp mode) (symbol-value mode))))

(defun lifestream--register-provider (provider)
  "Add PROVIDER, replacing the one with the same name.
If that one is on, move its hooks over, so files can be reloaded."
  (let* ((name (lifestream-provider-name provider))
         (old (lifestream--provider name))
         (enabled (and old (lifestream--provider-enabled-p old))))
    (when enabled (lifestream--toggle-provider name nil))
    (setq lifestream--providers
          (append (remq old lifestream--providers) (list provider)))
    (when enabled (lifestream--toggle-provider name t))
    name))

(defvar lifestream--pending-hooks nil
  "List of (HOOK . FUNCTION) to add once HOOK is defined.")

(defun lifestream--add-hook (hook function)
  "Add FUNCTION to HOOK, but not before HOOK is defined.
Otherwise `defcustom' would find a value and not set the default one, so
the package that HOOK belongs to would lose its own functions."
  (if (boundp hook)
      (add-hook hook function)
    (cl-pushnew (cons hook function) lifestream--pending-hooks :test #'equal)
    (add-hook 'after-load-functions #'lifestream--add-pending-hooks)))

(defun lifestream--remove-hook (hook function)
  "Undo `lifestream--add-hook' for HOOK and FUNCTION."
  (setq lifestream--pending-hooks
        (delete (cons hook function) lifestream--pending-hooks))
  (when (boundp hook) (remove-hook hook function)))

(defun lifestream--add-pending-hooks (&rest _)
  "Add the functions whose hooks are defined by now."
  (dolist (pending lifestream--pending-hooks)
    (when (boundp (car pending))
      (add-hook (car pending) (cdr pending))
      (setq lifestream--pending-hooks
            (remq pending lifestream--pending-hooks))))
  (unless lifestream--pending-hooks
    (remove-hook 'after-load-functions #'lifestream--add-pending-hooks)))

(defun lifestream--toggle-provider (name on)
  "Install the hooks of the provider called NAME if ON, else remove them."
  (let ((provider (lifestream--provider name)))
    (pcase-dolist (`(,hook ,action ,function)
                   (lifestream-provider-events provider))
      ;; A named function can be recognized, and removed, in the hook.
      (let ((handler (intern (format "lifestream--%s-on-%s" name hook))))
        (if (not on)
            (lifestream--remove-hook hook handler)
          (defalias handler
            (if (eq action 'visit)
                (lambda (&rest _)
                  (lifestream--time-provider-visit provider function))
              (lambda (&rest args)
                (when (and lifestream-mode (not lifestream-paused))
                  (with-demoted-errors "Lifestream: %S"
                    (lifestream-record name action (apply function args))))
                nil)))
          (lifestream--add-hook hook handler))))
    (when (lifestream-provider-timer provider)
      (cancel-timer (lifestream-provider-timer provider))
      (setf (lifestream-provider-timer provider) nil))
    (when-let* ((function (if on (lifestream-provider-enable provider)
                            (lifestream-provider-disable provider))))
      (funcall function))))

(defun lifestream--time-provider-visit (provider function)
  "Soon record a visit to what FUNCTION of PROVIDER describes by then."
  (when (lifestream-provider-timer provider)
    (cancel-timer (lifestream-provider-timer provider)))
  (setf (lifestream-provider-timer provider)
        (run-with-timer
         lifestream-visit-delay nil
         (lambda ()
           (setf (lifestream-provider-timer provider) nil)
           (when (and lifestream-mode (not lifestream-paused))
             (with-demoted-errors "Lifestream: %S"
               (with-current-buffer (window-buffer (selected-window))
                 (lifestream--record-visit
                  (lifestream--subject provider (funcall function)))))))))
  nil)

(defun lifestream--subject (provider document &optional file)
  "Return DOCUMENT, a plist from PROVIDER, as a subject with all properties.
If FILE is non-nil, use it as the file.  If DOCUMENT is nil, return nil."
  (when document
    (let ((name (lifestream-provider-name provider))
          (id (or (plist-get document :id) (error "Document without :id"))))
      (list :key (format "%s:%s" name id)
            :kind (or (plist-get document :kind)
                      (lifestream-provider-kind provider)
                      (symbol-name name))
            :file (or file (plist-get document :file)
                      (expand-file-name default-directory))
            ;; A document has one line in the stream.
            :title (replace-regexp-in-string
                    "[ \t]*[\n\r]+[ \t]*" " "
                    (string-trim
                     (substring-no-properties
                      (or (plist-get document :title) id))
                     "[\n\r]+" "[\n\r]+"))))))

(defun lifestream--ask-providers (accessor &rest args)
  "Return the first document described by an enabled provider, as a subject.
Call the functions that ACCESSOR returns, with ARGS.  If there are ARGS,
the first one is the document's file."
  (cl-some (lambda (provider)
             (when-let* ((function (funcall accessor provider))
                         ((lifestream--provider-enabled-p provider)))
               (condition-case err
                   (lifestream--subject provider (apply function args)
                                        (car args))
                 (error (message "Lifestream: %s: %s"
                                 (lifestream-provider-name provider)
                                 (error-message-string err))
                        nil))))
           lifestream--providers))

(defun lifestream--parse-key (key)
  "Return (PROVIDER . ID) for KEY, or nil if KEY is a file name.
PROVIDER is nil if it is not defined.  The KEY of a future document
already has this form."
  (cond ((consp key) key)
        ((file-name-absolute-p key) nil)
        ((string-match "\\`\\([^:]+\\):" key)
         (cons (lifestream--provider (match-string 1 key))
               (substring key (match-end 0))))))

(defun lifestream-project-directory ()
  "Return the project root, or else the directory, of the current buffer.
The value is absolute and ends in a slash."
  (let ((directory (file-name-as-directory
                    (expand-file-name default-directory))))
    (if-let* ((project (project-current nil directory)))
        (file-name-as-directory (expand-file-name (project-root project)))
      directory)))

(defun lifestream-visible (function)
  "Return the first non-nil value of FUNCTION in the visible buffers.
FUNCTION is called without arguments in the buffer of each window of the
selected frame, starting with the selected one.  This helps to describe
what is shown next to a list that stays selected."
  (cl-some (lambda (window)
             (with-current-buffer (window-buffer window)
               (funcall function)))
           (window-list nil 'no-minibuffer (selected-window))))

(defun lifestream-agent-document (program session title)
  "Describe a session of the coding agent PROGRAM in the current buffer.
SESSION is its ID, and TITLE its title; both may be nil.  Without SESSION,
there is one document per project."
  (let ((root (lifestream-project-directory)))
    (list :id (or session root)
          :kind "agent"
          :file root
          :title
          (concat
           program " · "
           (if (and lifestream-agent-titles title (not (string-empty-p title)))
               title
             (concat (file-name-nondirectory (directory-file-name root))
                     (and session
                          (format " · %s" (truncate-string-to-width
                                           session 8)))))))))

(defun lifestream--day-start (days)
  "Return the start of the day that is DAYS after today, as a float."
  (let ((day (decode-time)))
    (setf (decoded-time-hour day) 0
          (decoded-time-minute day) 0
          (decoded-time-second day) 0
          (decoded-time-day day) (+ (decoded-time-day day) days)
          (decoded-time-dst day) -1
          (decoded-time-zone day) nil)
    (float-time (encode-time day))))

;;;; Database

;; A list, so that rows of the database are documents as they are.
(cl-defstruct (lifestream-doc (:type list)
                              (:constructor lifestream--make-doc)
                              (:copier lifestream--copy-doc))
  "A document in a stream, at one time.

ID is the number of the document in the database, or nil if it is not
stored.  KEY is its key there.  If it is never recorded, KEY is a cons
\(PROVIDER . ID) instead, where ID can be any object.

COUNT is the number of events other than visits on the day of TIME.
ALL-DAY and OVERDUE are only for the future; see
`lifestream-defprovider'."
  id key kind file title time (count 1) all-day overdue)

(defvar lifestream--db nil "Open database handle, or nil.")

(defun lifestream--db ()
  "Return the database handle, opening the database if necessary."
  (unless (sqlite-available-p)
    (user-error "Lifestream needs an Emacs built with SQLite support"))
  (or lifestream--db
      (let ((file (expand-file-name lifestream-database-file)) db ok)
        (with-file-modes #o700
          (make-directory (file-name-directory file) t))
        (with-file-modes #o600
          (setq db (sqlite-open file)))
        (unwind-protect
            (progn
              (sqlite-pragma db "busy_timeout = 1000")
              (sqlite-pragma db "secure_delete = ON")
              (dolist (statement
                       '("CREATE TABLE IF NOT EXISTS documents (
                            id INTEGER PRIMARY KEY,
                            key TEXT NOT NULL UNIQUE,
                            kind TEXT NOT NULL,
                            file TEXT NOT NULL,
                            title TEXT NOT NULL)"
                         "CREATE INDEX IF NOT EXISTS documents_file
                            ON documents (file)"
                         "CREATE TABLE IF NOT EXISTS events (
                            id INTEGER PRIMARY KEY,
                            document INTEGER NOT NULL REFERENCES documents,
                            time REAL NOT NULL,
                            action TEXT NOT NULL)"
                         "CREATE INDEX IF NOT EXISTS events_document_time
                            ON events (document, time)"))
                (sqlite-execute db statement))
              (setq ok t))
          (unless ok (sqlite-close db)))
        (setq lifestream--db db))))

(defun lifestream--close ()
  "Close the database."
  (when lifestream--db
    (sqlite-close lifestream--db)
    (setq lifestream--db nil)))

(defun lifestream--call-in-transaction (function)
  "Call FUNCTION in a write transaction, rolling back if it fails.
Unlike `with-sqlite-transaction', signal an error if committing fails."
  (let ((db (lifestream--db)) ok)
    (sqlite-execute db "BEGIN IMMEDIATE")
    (unwind-protect
        (progn (funcall function)
               (sqlite-execute db "COMMIT")
               (setq ok t))
      (unless ok (ignore-errors (sqlite-execute db "ROLLBACK"))))))

(defun lifestream--describe (file)
  "Return the subject for FILE."
  (or (lifestream--ask-providers #'lifestream-provider-describe-file file)
      (list :key file :kind "file" :file file
            :title (file-name-nondirectory file))))

(defun lifestream--file-key-p (key)
  "Return non-nil if the document with KEY may be a file itself.
Others, such as Org entries, are only in a file."
  (let ((parsed (lifestream--parse-key key)))
    (or (null parsed)
        ;; It may belong to a provider that is not loaded.
        (null (car parsed))
        (lifestream-provider-describe-file (car parsed)))))

(defun lifestream--store (time action subject)
  "Store that ACTION happened to SUBJECT at TIME.
SUBJECT is a file name, or a plist as returned by `lifestream--subject'.
Files are described only now, to keep recording fast."
  (let* ((db (lifestream--db))
         (file (if (stringp subject) subject (plist-get subject :file)))
         (doc (if (stringp subject) (lifestream--describe file) subject))
         (key (plist-get doc :key))
         (values (list key (plist-get doc :kind) file (plist-get doc :title)))
         (id (caar (or (sqlite-select
                        db "SELECT id FROM documents WHERE key = ?" (list key))
                       ;; Falling back to the file name keeps one history
                       ;; when the key changes, e.g. because an integration
                       ;; was turned on or off.
                       (and (stringp subject)
                            (cl-remove-if-not
                             (lambda (row) (lifestream--file-key-p (cadr row)))
                             (sqlite-select
                              db "SELECT id, key FROM documents WHERE file = ?
                                  ORDER BY id DESC"
                              (list file))))))))
    (if id
        (sqlite-execute db "UPDATE documents
                            SET key = ?, kind = ?, file = ?, title = ?
                            WHERE id = ?"
                        (append values (list id)))
      (sqlite-execute db "INSERT INTO documents (key, kind, file, title)
                          VALUES (?, ?, ?, ?)"
                      values)
      (setq id (caar (sqlite-select db "SELECT last_insert_rowid()"))))
    (sqlite-execute db "INSERT INTO events (document, time, action)
                        VALUES (?, ?, ?)"
                    (list id time action))))

(defun lifestream-recent-directories ()
  "Return the directories of the documents recorded last, without duplicates."
  (delete-dups
   (cl-loop for (file) in (sqlite-select
                           (lifestream--db)
                           "SELECT d.file FROM documents d
                            JOIN events e ON e.document = d.id
                            GROUP BY d.id ORDER BY MAX(e.time) DESC LIMIT 500")
            for directory = (and (file-name-absolute-p file)
                                 (file-name-directory file))
            when (and directory (file-directory-p directory))
            collect directory)))

;;;; Recording

(defvar lifestream-paused nil
  "Non-nil means `lifestream-mode' records nothing for now.")

(defvar lifestream--queue nil
  "Events not yet stored, newest first, as lists (TIME ACTION SUBJECT).")

(defvar lifestream--flush-timer nil)

(defvar lifestream--last-seen (make-hash-table :test #'equal)
  "Map from document keys to the time of their last recorded event.
The key used here for a file is always its name.")

(defun lifestream--excluded-p (file)
  "Return non-nil if FILE must not be recorded."
  (or (file-remote-p file)
      ;; The :file of a provider may be something else.
      (and (file-name-absolute-p file)
           (file-in-directory-p file temporary-file-directory))
      (equal file (expand-file-name lifestream-database-file))
      (cl-some (lambda (rule)
                 (if (stringp rule)
                     (string-match-p rule file)
                   (funcall rule file)))
               lifestream-exclude)))

(defun lifestream--exclusion-test ()
  "Return a function like `lifestream--excluded-p' that remembers files.
Use it for many documents, as they share few places."
  (let ((known (make-hash-table :test #'equal)))
    (lambda (file)
      (let ((value (gethash file known 'unknown)))
        (if (eq value 'unknown)
            (puthash file (and (lifestream--excluded-p file) t) known)
          value)))))

(defun lifestream--subject-file (subject)
  "Return the file or directory name of SUBJECT."
  (if (stringp subject) subject (plist-get subject :file)))

(defun lifestream--subject-key (subject)
  "Return the string that identifies SUBJECT while it is not stored."
  (if (stringp subject) subject (plist-get subject :key)))

(defun lifestream--allowed (subject)
  "Return SUBJECT if it may be recorded now, else nil."
  (and subject
       (not lifestream-paused)
       (not (lifestream--excluded-p (lifestream--subject-file subject)))
       subject))

(defun lifestream--buffer-subject ()
  "Return the subject the current buffer shows, if it may be recorded."
  (unless (or lifestream-paused (string-prefix-p " " (buffer-name)))
    (lifestream--allowed
     (if buffer-file-name
         (expand-file-name buffer-file-name)
       (lifestream--ask-providers #'lifestream-provider-describe-buffer)))))

(defun lifestream-record (provider action document)
  "Record that ACTION happened to DOCUMENT now.
PROVIDER is the name of the provider that DOCUMENT belongs to, ACTION is a
string, and DOCUMENT a plist; see `lifestream-defprovider'.  Do nothing if
DOCUMENT is nil or excluded, or if PROVIDER or `lifestream-mode' is off."
  (when-let* ((lifestream-mode)
              (provider (or (lifestream--provider provider)
                            (error "No such provider: %s" provider)))
              ((lifestream--provider-enabled-p provider))
              (subject (lifestream--allowed
                        (lifestream--subject provider document))))
    (lifestream--record action subject)))

(defun lifestream--record-visit (subject)
  "Record a visit to SUBJECT, unless the visit options say otherwise.
If SUBJECT is nil, do nothing."
  (when (and lifestream-mode
             (lifestream--allowed subject)
             (>= (- (float-time)
                    (gethash (lifestream--subject-key subject)
                             lifestream--last-seen 0))
                 lifestream-visit-interval)
             (if (functionp lifestream-record-visits)
                 (funcall lifestream-record-visits
                          (lifestream--subject-file subject))
               lifestream-record-visits))
    (lifestream--record "visit" subject)))

(defun lifestream--record (action subject)
  "Queue an event saying that ACTION happened to SUBJECT now."
  (let ((now (float-time)))
    (puthash (lifestream--subject-key subject) now lifestream--last-seen)
    (push (list now action subject) lifestream--queue)
    (unless (memq lifestream--flush-timer timer-idle-list)
      (setq lifestream--flush-timer
            (run-with-idle-timer 2 nil #'lifestream--flush-quietly)))))

(defvar lifestream--flushed-hook nil
  "Hook run after events were written to the database.")

(defun lifestream--flush ()
  "Write queued events to the database.
If the database is locked, signal an error and keep the queue."
  (when lifestream--queue
    (let ((events lifestream--queue))
      (lifestream--call-in-transaction
       (lambda ()
         (dolist (event (reverse events))
           (condition-case err
               (apply #'lifestream--store event)
             (sqlite-locked-error (signal (car err) (cdr err)))
             ;; One bad event must not block the others forever.
             (error (message "Lifestream: dropped event for %s: %s"
                             (lifestream--subject-key (nth 2 event))
                             (error-message-string err)))))))
      (setq lifestream--queue
            (cl-set-difference lifestream--queue events :test #'eq)))
    (run-hooks 'lifestream--flushed-hook)))

(defun lifestream--flush-quietly ()
  "Like `lifestream--flush', but report errors as messages."
  (with-demoted-errors "Lifestream: %S" (lifestream--flush)))

(defun lifestream--on-save ()
  "Record that the current buffer was saved."
  (with-demoted-errors "Lifestream: %S"
    (when-let* ((file (and buffer-file-name (lifestream--buffer-subject))))
      (lifestream--record "save" file))))

(defvar lifestream--visit-timer nil)
(defvar lifestream--visit-buffer nil
  "Buffer whose visit `lifestream--visit-timer' is timing.")

(defun lifestream--cancel-visit ()
  "Stop timing the current visit."
  (when lifestream--visit-timer (cancel-timer lifestream--visit-timer))
  (setq lifestream--visit-timer nil
        lifestream--visit-buffer nil))

(defun lifestream--on-window-change (&optional _frame)
  "Start timing a visit if another buffer was selected."
  (let ((buffer (window-buffer (selected-window))))
    (unless (eq buffer lifestream--visit-buffer)
      (lifestream--cancel-visit)
      (when (and lifestream-record-visits
                 (or (buffer-local-value 'buffer-file-name buffer)
                     (cl-some #'lifestream-provider-describe-buffer
                              lifestream--providers)))
        (setq lifestream--visit-buffer buffer
              lifestream--visit-timer
              (run-with-timer lifestream-visit-delay nil
                              #'lifestream--finish-visit buffer))))))

(defun lifestream--finish-visit (buffer)
  "Record a visit to BUFFER if it is still selected."
  (lifestream--cancel-visit)
  (with-demoted-errors "Lifestream: %S"
    (when (and (buffer-live-p buffer)
               (eq buffer (window-buffer (selected-window))))
      (with-current-buffer buffer
        (lifestream--record-visit (lifestream--buffer-subject))))))

(defvar lifestream--started-providers nil
  "Names of the providers that `lifestream-mode' turned on.")

(defun lifestream--start-providers ()
  "Turn on `lifestream-providers', except those that are on already."
  (dolist (name (if (eq lifestream-providers t)
                    lifestream--included-providers
                  lifestream-providers))
    (condition-case err
        (progn
          (unless (lifestream--provider name)
            (require (intern (format "lifestream-%s" name))))
          (unless (lifestream--provider-enabled-p (lifestream--provider name))
            (funcall (lifestream--provider-mode name) 1)
            (push name lifestream--started-providers)))
      (error (display-warning 'lifestream
                              (format "Cannot turn on provider %s: %s"
                                      name (error-message-string err)))))))

(defun lifestream--stop-providers ()
  "Turn off the providers that `lifestream--start-providers' turned on."
  (while lifestream--started-providers
    (funcall (lifestream--provider-mode (pop lifestream--started-providers))
             -1)))

(defun lifestream--on-exit ()
  "Store pending events before Emacs exits."
  (lifestream--flush-quietly)
  (lifestream--close))

;;;###autoload
(define-minor-mode lifestream-mode
  "Record the files you read and save, and more.
The option `lifestream-providers' says what else to record.
Use \\[lifestream] to look at them, and \\[lifestream-toggle-pause] to
stop recording for a while."
  :global t
  (remove-hook 'after-save-hook #'lifestream--on-save)
  (remove-hook 'window-buffer-change-functions #'lifestream--on-window-change)
  (remove-hook 'window-selection-change-functions #'lifestream--on-window-change)
  (remove-hook 'kill-emacs-hook #'lifestream--on-exit)
  (lifestream--cancel-visit)
  (lifestream--stop-providers)
  (cond
   ((not lifestream-mode)
    (when (timerp lifestream--flush-timer)
      (cancel-timer lifestream--flush-timer))
    (lifestream--on-exit))
   ((not (sqlite-available-p))
    (setq lifestream-mode nil)
    (user-error "Lifestream needs an Emacs built with SQLite support"))
   (t
    (add-hook 'after-save-hook #'lifestream--on-save)
    (add-hook 'window-buffer-change-functions #'lifestream--on-window-change)
    (add-hook 'window-selection-change-functions #'lifestream--on-window-change)
    (add-hook 'kill-emacs-hook #'lifestream--on-exit)
    (lifestream--start-providers)
    ;; The buffer already selected counts too.
    (lifestream--on-window-change))))

(defun lifestream-toggle-pause ()
  "Pause or resume recording."
  (interactive)
  (setq lifestream-paused (not lifestream-paused))
  (force-mode-line-update t)
  (message "Lifestream recording %s" (if lifestream-paused "paused" "resumed")))

;;;; Entry points

;; These are here and not autoloaded from lifestream-view.el, because an
;; autoload for this file must not lead to another one.

(autoload 'lifestream--show "lifestream-view")
(autoload 'lifestream-search "lifestream-search" nil t)
(autoload 'lifestream-worklog "lifestream-worklog" nil t)

(declare-function bookmark-get-handler "bookmark" (bookmark-name-or-record))
(declare-function bookmark-maybe-load-default-file "bookmark" ())
(declare-function bookmark-name-from-full-record "bookmark" (bookmark-record))
(declare-function bookmark-prop-get "bookmark" (bookmark-name-or-record prop))
(defvar bookmark-alist)

;;;###autoload
(defun lifestream ()
  "Show the stream of what you have worked on, newest first."
  (interactive)
  (lifestream--show "*lifestream*" nil))

;;;###autoload
(defun lifestream-project ()
  "Show the part of the stream that belongs to the current project.
This includes its files, and terminals and agents used in it.  Outside of
any project, ask for one."
  (interactive)
  (let* ((default-directory
          ;; In the stream, the document at point says which project.
          (or (when-let* (((derived-mode-p 'lifestream-view-mode))
                          (file (lifestream-doc-file (get-text-property
                                        (point) 'lifestream-document)))
                          ((file-name-absolute-p file))
                          (directory (file-name-directory file))
                          ((file-directory-p directory)))
                directory)
              default-directory))
         (project (project-current t)))
    (lifestream--show (format "*lifestream: %s*" (project-name project))
                      (file-name-as-directory
                       (expand-file-name (project-root project))))))

;;;###autoload
(defun lifestream-jump-to-bookmark (bookmark)
  "Show the stream saved as BOOKMARK."
  (lifestream--show (format "*lifestream: %s*"
                            (if (stringp bookmark) bookmark
                              (bookmark-name-from-full-record bookmark)))
                    (bookmark-prop-get bookmark 'directory)
                    (bookmark-prop-get bookmark 'filter)))

;;;###autoload
(defun lifestream-stream (name)
  "Show the saved stream called NAME."
  (interactive
   (progn
     (require 'bookmark)
     (bookmark-maybe-load-default-file)
     (let ((names (cl-loop for bookmark in bookmark-alist
                           when (eq (bookmark-get-handler bookmark)
                                    'lifestream-jump-to-bookmark)
                           collect (bookmark-name-from-full-record bookmark))))
       (unless names (user-error "No saved streams"))
       (list (completing-read "Stream: " names nil t)))))
  (lifestream-jump-to-bookmark name))

;;;; Org links

(autoload 'lifestream-follow-link "lifestream-view")
(declare-function org-link-set-parameters "ol" (type &rest parameters))

(with-eval-after-load 'ol
  (org-link-set-parameters
   "lifestream"
   :follow #'lifestream-follow-link
   ;; It means nothing to others.
   :export (lambda (path description &rest _) (or description path))))

;;;; Consult

(defcustom lifestream-consult-buffer t
  "Whether `consult-buffer' offers the documents that were used recently.
This works while `lifestream-mode' is on."
  :type 'boolean)

(with-eval-after-load 'consult
  (require 'lifestream-consult nil t))

(provide 'lifestream)
;;; lifestream.el ends here
