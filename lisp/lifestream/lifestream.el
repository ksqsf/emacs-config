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
;; - `lifestream-org-mode' adds Org tasks done, clocked and captured.
;; - `lifestream-org-agenda-mode' shows your agenda as the future.
;;
;; To write another one, see `lifestream-defprovider'.
;;
;; `lifestream-snooze' puts a document into the future, as a reminder: it
;; comes back to the top of the stream at that time.
;;
;; If you use Consult, `consult-buffer' offers recent documents, too; see
;; `lifestream-consult-buffer'.
;;
;; In the stream, `/' narrows it; see `lifestream-filter'.  A narrowed stream
;; can be saved, as a bookmark.  `a' shows what else was going on around the
;; time of a document, `h' its history, and `S' summarizes the stream.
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
  '(denote terminal agent-shell git gnus mu4e notmuch elfeed eww org org-agenda)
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
  snooze enable disable timer)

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
                    returning the target of an Org link to it, or nil
  :snooze           function for `lifestream-snooze', see below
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
            :title (substring-no-properties
                    (or (plist-get document :title) id))))))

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

;;;; Database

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
                            (sqlite-select
                             db "SELECT id FROM documents WHERE file = ?
                                 ORDER BY id DESC LIMIT 1"
                             (list file)))))))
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
            (cl-set-difference lifestream--queue events :test #'eq)))))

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

;;;; Viewer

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

(defvar-local lifestream--as-of nil
  "Show the stream as it was at this time, or now if nil.")
(defvar-local lifestream--limit nil
  "Maximum number of documents to show.")
(defvar-local lifestream--visits nil
  "Buffer-local value of `lifestream-show-visits'.")

(defvar-local lifestream--directory nil
  "If non-nil, show only documents in this directory.")

(defvar-local lifestream--around nil
  "If non-nil, show only activity in this interval, a cons (START . END).")

(defun lifestream--select (as-of limit visits &optional directory since)
  "Return at most LIMIT documents as of time AS-OF, latest first.
If VISITS is nil, ignore visits.  If DIRECTORY is non-nil, return only
documents in it; it must be absolute and end in a slash.  If SINCE is
non-nil, ignore activity before that time.

They are of type `lifestream-doc'."
  (sqlite-select
   (lifestream--db)
   (format
    "WITH latest AS (
       SELECT document, MAX(time) AS time FROM events
       WHERE time <= ? AND time >= ? %s %s
       GROUP BY document ORDER BY 2 DESC LIMIT ?)
     SELECT d.id, d.key, d.kind, d.file, d.title, l.time,
            (SELECT COUNT(*) FROM events e
             WHERE e.document = l.document AND e.action <> 'visit'
               AND e.time <= l.time AND e.time >= ?
               AND e.time >= CAST(strftime('%%s',
                     date(l.time, 'unixepoch', 'localtime'), 'utc') AS REAL))
     FROM latest l JOIN documents d ON d.id = l.document
     ORDER BY l.time DESC"
    (if visits "" "AND action <> 'visit'")
    (if directory
        "AND document IN (SELECT id FROM documents
                          WHERE substr(file, 1, length(?)) = ?)"
      ""))
   `(,as-of ,(or since 0) ,@(and directory (list directory directory)) ,limit
            ,(or since 0))))

(defvar-local lifestream--future-days nil
  "Buffer-local value of `lifestream-future-days'.")
(defvar-local lifestream--future-cache nil
  "Cons of the time when the future was computed, and the documents.")

(defconst lifestream--future-cache-seconds 300
  "Seconds after which the future is computed again.")

(defvar-local lifestream--filter ""
  "Filter of the stream; see `lifestream-filter'.")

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

(defun lifestream--list-live (accessor &rest args)
  "Return the documents that providers list when called with ARGS.
ACCESSOR returns the function of a provider to call."
  (cl-loop
   for provider in lifestream--providers
   for function = (funcall accessor provider)
   when (and function (lifestream--provider-enabled-p provider))
   append (condition-case err
              (mapcar (lambda (document)
                        (let ((subject (lifestream--subject provider document)))
                          (lifestream--make-doc
                           :key (if (plist-get document :recorded)
                                    (plist-get subject :key)
                                  (cons provider (plist-get document :id)))
                           :kind (plist-get subject :kind)
                           :file (plist-get subject :file)
                           :title (plist-get subject :title)
                           :time (plist-get document :time)
                           :all-day (plist-get document :all-day)
                           :overdue (plist-get document :overdue))))
                      (apply function args))
            (error (message "Lifestream: %s: %s"
                            (lifestream-provider-name provider)
                            (error-message-string err))
                   nil))))

(defun lifestream--reminders (start end)
  "Return the documents with a reminder between START and END."
  (sqlite-select
   (lifestream--db)
   "SELECT d.id, d.key, d.kind, d.file, d.title, e.time, 1
    FROM events e JOIN documents d ON d.id = e.document
    WHERE e.action = 'reminder' AND e.time > ? AND e.time <= ?"
   (list start end)))

(defconst lifestream--filter-keys '("kind" "in" "since" "until" "on")
  "Words that have a meaning before a colon in a filter.")

(defun lifestream--filter-terms (filter)
  "Split the string FILTER into terms.
Each term is a list (NEGATED KEY VALUE STRING), where KEY is nil for plain
text, and STRING is the term as it was written."
  (let ((start 0) terms)
    (while (string-match
            (rx (group (? "-"))
                (? (group (+ (any "a-z"))) ":")
                (or (seq "\"" (group (* (not "\""))) (? "\""))
                    (group (+ (not (any " \t\n\""))))))
            filter start)
      (let* ((string (match-string 0 filter))
             (negated (equal (match-string 1 filter) "-"))
             (key (match-string 2 filter))
             (value (or (match-string 3 filter) (match-string 4 filter))))
        (setq start (match-end 0))
        ;; Other words before a colon are text, e.g. in an address.
        (unless (or (null key) (member key lifestream--filter-keys))
          (setq value (concat key ":" value)
                key nil))
        (unless (string-empty-p value)
          (push (list negated key value string) terms))))
    (nreverse terms)))

(defun lifestream--parse-date (string)
  "Return (START . END) of the day or month that STRING means.
Signal a `user-error' if it means none."
  (cond
   ((equal string "today") (lifestream--day-range 0))
   ((equal string "yesterday") (lifestream--day-range -1))
   ((equal string "tomorrow") (lifestream--day-range 1))
   ((string-match "\\`\\([0-9]+\\)\\([dwmy]\\)\\'" string)
    (lifestream--day-range
     (- (* (string-to-number (match-string 1 string))
           (pcase (match-string 2 string) ("d" 1) ("w" 7) ("m" 30) ("y" 365))))))
   ((string-match
     "\\`\\([0-9]\\{4\\}\\)-\\([0-9]\\{2\\}\\)\\(?:-\\([0-9]\\{2\\}\\)\\)?\\'" string)
    (let* ((year (string-to-number (match-string 1 string)))
           (month (string-to-number (match-string 2 string)))
           (day (and (match-string 3 string)
                     (string-to-number (match-string 3 string))))
           (time (lambda (month day)
                   (float-time (encode-time (list 0 0 0 day month year nil -1 nil))))))
      (if day
          (cons (funcall time month day) (- (funcall time month (1+ day)) 0.001))
        (cons (funcall time month 1) (- (funcall time (1+ month) 1) 0.001)))))
   (t (user-error "Not a date: %s" string))))

(defun lifestream--day-range (days)
  "Return (START . END) of the day that is DAYS after today."
  (cons (lifestream--day-start days) (- (lifestream--day-start (1+ days)) 0.001)))

(defun lifestream--term-predicate (key value)
  "Return a function that tells if a document matches VALUE for KEY."
  (let ((text (downcase value)))
    (pcase key
      ("kind" (let ((kinds (split-string text "," t)))
                (lambda (doc) (member (lifestream-doc-kind doc) kinds))))
      ("in" (lambda (doc) (string-search text (lifestream--place-text doc))))
      ("since" (let ((time (car (lifestream--parse-date text))))
                 (lambda (doc) (>= (lifestream-doc-time doc) time))))
      ("until" (let ((time (cdr (lifestream--parse-date text))))
                 (lambda (doc) (<= (lifestream-doc-time doc) time))))
      ("on" (pcase-let ((`(,start . ,end) (lifestream--parse-date text)))
              (lambda (doc) (<= start (lifestream-doc-time doc) end))))
      (_ (lambda (doc)
           (or (string-search text (downcase (lifestream-doc-title doc)))
               (string-search text (lifestream--place-text doc))
               (string-search text (lifestream-doc-kind doc))))))))

(defun lifestream--place-text (doc)
  "Return the text to search for the place of DOC."
  (let ((file (lifestream-doc-file doc)))
    (downcase (if (file-name-absolute-p file)
                  (concat file "\n" (abbreviate-file-name file))
                file))))

(defun lifestream--parse-filter (filter)
  "Return (PREDICATE UNTIL SINCE) for the string FILTER.
PREDICATE tells if a document matches.  UNTIL is the last time that the
filter lets through, or nil: each document is to be shown at its latest
activity before that, not left out because of a later one.  SINCE is the
first time, or nil."
  (let (predicates until since)
    (pcase-dolist (`(,negated ,key ,value ,_) (lifestream--filter-terms filter))
      (let ((predicate (lifestream--term-predicate key value)))
        (when (and (not negated) (member key '("until" "on")))
          (let ((end (cdr (lifestream--parse-date (downcase value)))))
            (setq until (if until (min until end) end))))
        (when (and (not negated) (member key '("since" "on")))
          (let ((start (car (lifestream--parse-date (downcase value)))))
            (setq since (if since (max since start) start))))
        (push (if negated (lambda (doc) (not (funcall predicate doc))) predicate)
              predicates)))
    (list (lambda (doc)
            (cl-every (lambda (predicate) (funcall predicate doc)) predicates))
          until since)))

(defun lifestream--until ()
  "Return the time to show the stream as of, or nil for the present."
  (let ((times (delq nil (list (nth 1 (lifestream--parse-filter lifestream--filter))
                               lifestream--as-of
                               (cdr lifestream--around)))))
    (and times
         (let ((time (apply #'min times)))
           ;; The end of today is still the present.
           (and (or lifestream--as-of lifestream--around (< time (float-time)))
                time)))))

(defconst lifestream--live-limit 5000
  "Number of documents to ask providers for when there is a filter.")

(defvar lifestream--candidates nil
  "If a hash table, it caches the documents to filter.")

(defun lifestream--candidates (as-of limit)
  "Return documents as of time AS-OF or now if nil, latest first.
If LIMIT is nil, return all."
  (let* ((now (float-time))
         ;; Reminders are stored with a time in the future.
         (time (if as-of (min as-of now) now))
         (stored (lifestream--select time (or limit -1) lifestream--visits
                                     lifestream--directory
                                     (car lifestream--around)))
         (live (lifestream--list-live #'lifestream-provider-past
                                      time (or limit lifestream--live-limit)
                                      lifestream--directory)))
    (setq live
          (let ((excluded (make-hash-table :test #'equal)))
            (cl-remove-if
             (lambda (doc)
               (or (and lifestream--around
                        (< (lifestream-doc-time doc) (car lifestream--around)))
                   ;; Many documents share few places.
                   (with-memoization (gethash (lifestream-doc-file doc) excluded)
                     (and (lifestream--excluded-p (lifestream-doc-file doc)) t))))
             live)))
    (if live
        (sort (lifestream--merge live stored)
              (lambda (a b) (> (lifestream-doc-time a) (lifestream-doc-time b))))
      stored)))

(defun lifestream--merge (live stored)
  "Return the documents in LIVE and STORED, each of them once.
A document in both is shown at its latest activity, with the title from
LIVE."
  (let ((by-id (make-hash-table)) (seen (make-hash-table)) merged)
    (dolist (doc stored) (puthash (lifestream-doc-id doc) doc by-id))
    (dolist (doc live)
      (let* ((key (lifestream-doc-key doc))
             (id (and (stringp key)
                      (caar (sqlite-select
                             (lifestream--db)
                             "SELECT id FROM documents WHERE key = ?"
                             (list key)))))
             (other (and id (gethash id by-id)))
             (new (lifestream--copy-doc doc)))
        (when id
          (puthash id t seen)
          (setf (lifestream-doc-id new) id))
        (when other
          (let ((time (lifestream-doc-time doc))
                (other-time (lifestream-doc-time other)))
            ;; The count is that of the day.
            (when (= (time-to-days time) (time-to-days other-time))
              (setf (lifestream-doc-count new)
                    (max 1 (lifestream-doc-count other))))
            (when (>= other-time time)
              (setq new (lifestream--copy-doc other))
              (setf (lifestream-doc-title new) (lifestream-doc-title doc)))))
        (push new merged)))
    (nconc merged
           (cl-remove-if (lambda (doc) (gethash (lifestream-doc-id doc) seen))
                         stored))))

(defun lifestream--past ()
  "Return the past documents to show, latest first.
Return one more than `lifestream--limit' if there are more."
  (let ((limit (1+ lifestream--limit))
        (until (lifestream--until)))
    (if (string-blank-p lifestream--filter)
        (take limit (lifestream--candidates until limit))
      (let ((predicate (car (lifestream--parse-filter lifestream--filter)))
            (docs (if lifestream--candidates
                      (with-memoization (gethash until lifestream--candidates)
                        (lifestream--candidates until nil))
                    (lifestream--candidates until nil))))
        (cl-loop with count = 0
                 for doc in docs
                 while (< count limit)
                 when (funcall predicate doc)
                 collect doc and do (cl-incf count))))))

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

(defun lifestream--future ()
  "Return the future documents to show, latest first, then overdue ones."
  (when (and lifestream--future-days (not (lifestream--until)))
    (let ((now (float-time))
          (today (lifestream--day-start 0))
          (predicate (car (lifestream--parse-filter lifestream--filter))))
      (unless (and lifestream--future-cache
                   (< (- now (car lifestream--future-cache))
                      lifestream--future-cache-seconds)
                   (>= (car lifestream--future-cache) today))
        (setq lifestream--future-cache
              (cons now (lifestream--list-live
                         #'lifestream-provider-future
                         now
                         (lifestream--day-start (1+ lifestream--future-days))))))
      (sort (cl-remove-if-not
             (lambda (doc)
               (and (or (lifestream-doc-overdue doc)
                        (>= (lifestream-doc-time doc) (if (lifestream-doc-all-day doc) today now)))
                    (or (not lifestream--directory)
                        (string-prefix-p lifestream--directory (lifestream-doc-file doc)))
                    (funcall predicate doc)))
             (append (lifestream--reminders
                      now (lifestream--day-start (1+ lifestream--future-days)))
                     (cdr lifestream--future-cache)))
            (lambda (a b)
              (if (eq (not (lifestream-doc-overdue a)) (not (lifestream-doc-overdue b)))
                  (> (lifestream-doc-time a) (lifestream-doc-time b))
                (lifestream-doc-overdue b)))))))

(defun lifestream--future-heading (doc)
  "Return the heading for DOC, as returned by `lifestream--future'."
  (let* ((time (lifestream-doc-time doc))
         (days (- (time-to-days time) (time-to-days nil)))
         (date (format-time-string "%a %d %b" time)))
    (cond ((lifestream-doc-overdue doc) "Overdue")
          ((= days 0) (concat "Later today · " date))
          ((= days 1) (concat "Tomorrow · " date))
          (t (format "%s · in %d days" date days)))))

(defun lifestream--day-heading (doc)
  "Return the heading for DOC, as returned by `lifestream--select'."
  (let* ((time (lifestream-doc-time doc))
         (days (- (time-to-days nil) (time-to-days time)))
         (date (format-time-string
                (if (equal (format-time-string "%Y" time)
                           (format-time-string "%Y"))
                    "%a %d %b" "%a %d %b %Y")
                time)))
    (pcase days
      (0 (concat "Today · " date))
      (1 (concat "Yesterday · " date))
      (_ date))))

(defun lifestream--glyph (kind key visited)
  "Return the string that marks a document with KIND and KEY.
VISITED means that the document was only visited."
  (let ((provider (car (lifestream--parse-key key))))
    (cond ((cdr (assoc kind lifestream-kind-glyphs)))
          ((and provider (lifestream-provider-glyph provider)))
          (visited "·")
          (t "✎"))))

(defun lifestream--insert-document (doc)
  "Insert a line for DOC, as returned by `lifestream--select'."
  (let* ((id (lifestream-doc-id doc))
         (key (lifestream-doc-key doc))
         (kind (lifestream-doc-kind doc))
         (file (lifestream-doc-file doc))
         (title (lifestream-doc-title doc))
         (time (lifestream-doc-time doc))
         (count (lifestream-doc-count doc))
         (all-day (lifestream-doc-all-day doc))
         (overdue (lifestream-doc-overdue doc))
         (start (point))
         (visited (zerop count)))
    (insert "  " (propertize (cond ((not all-day) (format-time-string "%H:%M" time))
                                   (overdue (format "%4dd"
                                                    (- (time-to-days time)
                                                       (time-to-days nil))))
                                   (t "     "))
                             'face 'lifestream-detail)
            "  " (lifestream--glyph kind key visited) " "
            (propertize (truncate-string-to-width title 48 nil nil t)
                        'face (cond (overdue 'lifestream-overdue)
                                    ((and visited (eq lifestream--visits 'dim))
                                     'lifestream-visit)
                                    (t 'default)))
            (propertize " " 'display '(space :align-to 62))
            (propertize
             (concat (string-pad (if (> count 1) (format "×%d" count) "") 5)
                     (if (equal kind "file") "" (format "[%s] " kind))
                     (if (file-name-absolute-p file)
                         (abbreviate-file-name
                          (if id (file-name-directory file) file))
                       file))
             'face 'lifestream-detail)
            "\n")
    (add-text-properties start (point) (list 'lifestream-document doc
                                             'help-echo file))))

(defun lifestream--document-at-point ()
  "Return the document at point, or signal an error."
  (or (get-text-property (point) 'lifestream-document)
      (user-error "No document here")))

(defun lifestream--goto-document (doc)
  "Move to DOC and return non-nil, if it is shown."
  (goto-char (point-min))
  (let (found)
    (while (and (not (setq found (lifestream--same-document-p
                                  doc (get-text-property
                                       (point) 'lifestream-document))))
                (zerop (forward-line 1))
                (not (eobp))))
    found))

(defun lifestream--reminder-p (doc)
  "Return non-nil if DOC is a reminder that is still in the future."
  (and (lifestream-doc-id doc) (> (lifestream-doc-time doc) (float-time))))

(defun lifestream--same-document-p (a b)
  "Return non-nil if A and B are lines for the same document."
  (and a b
       (if (lifestream-doc-id a)
           (and (eql (lifestream-doc-id a) (lifestream-doc-id b))
                ;; A document can be in the past and have a reminder.
                (eq (lifestream--reminder-p a) (lifestream--reminder-p b)))
         (and (null (lifestream-doc-id b))
              (equal (lifestream-doc-key a) (lifestream-doc-key b))
              (or (stringp (lifestream-doc-key a))
                  ;; The same document can be in the future more than once.
                  (equal (lifestream-doc-time a) (lifestream-doc-time b)))))))

(defun lifestream--insert-documents (docs heading-function)
  "Insert DOCS, grouped under the headings that HEADING-FUNCTION returns."
  (let (last)
    (dolist (doc docs)
      (let ((heading (funcall heading-function doc)))
        (unless (equal heading last)
          (insert (if last "\n" "")
                  (propertize heading 'face 'lifestream-day) "\n")
          (setq last heading)))
      (lifestream--insert-document doc))))

(defun lifestream--refresh (&optional reset)
  "Redraw the stream, keeping point on the same document.
If RESET is non-nil, move to the present instead."
  (lifestream--flush-quietly)
  (let* ((inhibit-read-only t)
         (old (and (not reset) (get-text-property (point) 'lifestream-document)))
         (old-line (line-number-at-pos))
         (empty (bobp))
         (docs (lifestream--past))
         (more (> (length docs) lifestream--limit))
         (future (lifestream--future))
         present)
    (erase-buffer)
    (when future
      (lifestream--insert-documents future #'lifestream--future-heading)
      (insert "\n" (propertize (format-time-string "──── now · %H:%M ────")
                               'face 'lifestream-detail)
              "\n\n"))
    (setq present (point))
    (lifestream--insert-documents (take lifestream--limit docs)
                                  #'lifestream--day-heading)
    (cond ((null docs)
           (insert (if (string-blank-p lifestream--filter)
                       "Nothing recorded yet.\n"
                     "Nothing matches.\n")))
          (more (insert (substitute-command-keys
                         "\n\\<lifestream-view-mode-map>\\[lifestream-more] shows older documents\n"))))
    (cond
     ((and old (lifestream--goto-document old)))
     ((or reset empty)
      (goto-char present)
      (when docs (forward-line 1))
      ;; Show the near future above the present.
      (when (eq (window-buffer) (current-buffer))
        (recenter (/ (window-body-height) 3))))
     (t (goto-char (point-min))
        (forward-line (1- old-line))))))

(defun lifestream--revert (&rest _)
  "Redraw the stream, computing the future again."
  (setq lifestream--future-cache nil)
  (lifestream--refresh))

(defun lifestream--header-line ()
  "Return the header line of the viewer."
  (concat " Lifestream · "
          (if lifestream--directory
              (concat (abbreviate-file-name lifestream--directory) " · ")
            "")
          (cond (lifestream--around
                 (concat (format-time-string "%a %d %b %H:%M–"
                                             (car lifestream--around))
                         (format-time-string "%H:%M" (cdr lifestream--around))))
                (lifestream--as-of
                 (format-time-string "as of %F" lifestream--as-of))
                (t "now"))
          (if (string-blank-p lifestream--filter) ""
            (concat " · " (propertize (string-replace "%" "%%" lifestream--filter)
                                      'face 'lifestream-day)))
          (if lifestream--visits "" " · without visits")
          (cond ((not lifestream-mode) " · not recording")
                (lifestream-paused " · paused")
                (t ""))))

(autoload 'lifestream-summarize "lifestream-summary" nil t)

(defvar-keymap lifestream-view-mode-map
  :parent special-mode-map
  "RET" #'lifestream-open
  "o"   #'lifestream-open-other-window
  "n"   #'next-line
  "p"   #'previous-line
  "j"   #'lifestream-goto-date
  "."   #'lifestream-goto-now
  "m"   #'lifestream-more
  "f"   #'lifestream-toggle-future
  "/"   #'lifestream-filter
  "w"   #'lifestream-widen
  "i"   #'lifestream-project
  "s"   #'lifestream-save-stream
  "b"   #'lifestream-stream
  "a"   #'lifestream-around
  "+"   #'lifestream-around-more
  "-"   #'lifestream-around-less
  "h"   #'lifestream-history
  "S"   #'lifestream-summarize
  "v"   #'lifestream-toggle-visits
  "z"   #'lifestream-snooze
  "D"   #'lifestream-forget
  "P"   #'lifestream-toggle-pause)

(define-derived-mode lifestream-view-mode special-mode "Lifestream"
  "Major mode for looking at your stream.

\\{lifestream-view-mode-map}"
  :interactive nil
  (setq truncate-lines t
        lifestream--limit lifestream-page-size
        lifestream--visits lifestream-show-visits
        lifestream--future-days lifestream-future-days
        header-line-format '(:eval (lifestream--header-line)))
  (setq-local revert-buffer-function #'lifestream--revert
              bookmark-make-record-function #'lifestream--make-bookmark)
  (hl-line-mode 1))

(defun lifestream--show (buffer-name directory &optional filter around)
  "Show the stream in BUFFER-NAME, limited to DIRECTORY if non-nil.
FILTER is as in `lifestream-filter', and AROUND as the variable
`lifestream--around'."
  (pop-to-buffer-same-window (get-buffer-create buffer-name))
  (unless (derived-mode-p 'lifestream-view-mode)
    (lifestream-view-mode))
  (setq lifestream--directory directory
        lifestream--filter (or filter "")
        lifestream--around around
        lifestream--as-of nil
        lifestream--future-cache nil)
  (lifestream--refresh t))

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

;;;; Filtering

(defvar lifestream--filter-history nil)

(defun lifestream--complete-filter ()
  "Complete the keys and kinds in a filter, for `completion-at-point'."
  (let ((end (point))
        (start (save-excursion
                 (skip-chars-backward "^ \t\n" (minibuffer-prompt-end))
                 (skip-chars-forward "-")
                 (point))))
    (if (save-excursion (goto-char start) (looking-at "kind:"))
        (list (save-excursion (skip-chars-backward "^:,") (point)) end
              (delete-dups
               (append (mapcar #'car (sqlite-select
                                      (lifestream--db)
                                      "SELECT DISTINCT kind FROM documents"))
                       (delq nil (mapcar #'lifestream-provider-kind
                                         lifestream--providers))))
              :exclusive 'no)
      (list start end
            (mapcar (lambda (key) (concat key ":")) lifestream--filter-keys)
            :exclusive 'no))))

(defun lifestream--read-filter ()
  "Read a filter for the current buffer, showing its effect meanwhile."
  (let* ((window (selected-window))
         (buffer (current-buffer))
         (old lifestream--filter)
         (shown old)
         (lifestream--candidates (make-hash-table :test #'equal))
         timer done
         (show (lambda (filter)
                 (when (and (not (equal filter shown))
                            (window-live-p window)
                            (eq buffer (window-buffer window)))
                   (with-selected-window window
                     ;; A date may be incomplete; then change nothing.
                     (when (ignore-errors (lifestream--parse-filter filter))
                       (setq shown filter
                             lifestream--filter filter)
                       (lifestream--refresh t))))))
         (changed (lambda (&rest _)
                    (when timer (cancel-timer timer))
                    (let ((minibuffer (current-buffer)))
                      (setq timer
                            (run-with-idle-timer
                             0.1 nil
                             (lambda ()
                               (when (buffer-live-p minibuffer)
                                 (funcall show
                                          (with-current-buffer minibuffer
                                            (minibuffer-contents-no-properties)))))))))))
    (unwind-protect
        (prog1 (minibuffer-with-setup-hook
                   (lambda ()
                     (add-hook 'after-change-functions changed nil t)
                     (add-hook 'completion-at-point-functions
                               #'lifestream--complete-filter nil t))
                 (read-from-minibuffer
                  "Filter (text, kind: in: since: until: on: -not): "
                  (if (string-blank-p old) "" (concat (string-trim old) " "))
                  (define-keymap :parent minibuffer-local-map
                    "TAB" #'completion-at-point)
                  nil 'lifestream--filter-history))
          (setq done t))
      (when timer (cancel-timer timer))
      (unless done (funcall show old)))))

(defun lifestream-filter (filter)
  "Show only the documents that match FILTER.
Interactively, edit the current filter; the stream changes as you type.

FILTER is a string of terms separated by spaces.  Documents must match all
of them.  Case does not matter.  Terms are:

  TEXT          the title, place or kind contains TEXT
  kind:KIND     the kind is KIND; or one of several, as in kind:mail,web
  in:TEXT       the place contains TEXT: the file name, or for example the
                mail group, feed or web site
  since:DATE    the latest activity was on DATE or later
  until:DATE    show the stream as it was at the end of DATE
  on:DATE       both
  -TERM         TERM does not match

DATE is today, yesterday, tomorrow, 2026-12-31, 2026-12 for a month, or an
age like 3d, 2w, 6m or 1y.  Put double quotes around TEXT that contains
spaces, as in \"two words\" or in:\"My Files\"."
  (interactive (list (lifestream--read-filter)) lifestream-view-mode)
  (lifestream--parse-filter filter)     ; Signal errors first.
  (setq lifestream--filter (string-trim filter)
        lifestream--limit lifestream-page-size)
  (lifestream--refresh t))

(defun lifestream-widen ()
  "Remove the last term of the filter."
  (interactive nil lifestream-view-mode)
  (let ((terms (lifestream--filter-terms lifestream--filter)))
    (unless terms (user-error "No filter"))
    (lifestream-filter (mapconcat (lambda (term) (nth 3 term))
                                  (butlast terms) " "))))

;;;; Saved streams

(declare-function bookmark-get-handler "bookmark" (bookmark-name-or-record))
(declare-function bookmark-maybe-load-default-file "bookmark" ())
(declare-function bookmark-name-from-full-record "bookmark" (bookmark-record))
(declare-function bookmark-prop-get "bookmark" (bookmark-name-or-record prop))
(declare-function bookmark-set "bookmark" (&optional name no-overwrite))
(defvar bookmark-alist)

(defun lifestream--make-bookmark ()
  "Return a bookmark record for the current stream."
  `(,(string-trim (concat "Stream "
                          (if lifestream--directory
                              (concat (file-name-nondirectory
                                       (directory-file-name lifestream--directory))
                                      " ")
                            "")
                          lifestream--filter))
    (handler . lifestream-jump-to-bookmark)
    (filter . ,lifestream--filter)
    (directory . ,lifestream--directory)))

;;;###autoload
(defun lifestream-jump-to-bookmark (bookmark)
  "Show the stream saved as BOOKMARK."
  (lifestream--show (format "*lifestream: %s*"
                            (if (stringp bookmark) bookmark
                              (bookmark-name-from-full-record bookmark)))
                    (bookmark-prop-get bookmark 'directory)
                    (bookmark-prop-get bookmark 'filter)))

(defun lifestream-save-stream (name)
  "Save the current stream, with its filter and project, as NAME.
It is an ordinary bookmark.  Dates like 7d stay relative."
  (interactive (list (read-string "Save stream as: "
                                  (car (lifestream--make-bookmark))))
               lifestream-view-mode)
  (when lifestream--around
    (user-error "Cannot save this; use a filter with on: instead"))
  (require 'bookmark)
  (when (string-blank-p name) (user-error "A stream needs a name"))
  (bookmark-maybe-load-default-file)
  (when (and (assoc name bookmark-alist)
             (not (y-or-n-p (format "Replace the bookmark %s? " name))))
    (user-error "Not saved"))
  (bookmark-set name)
  (message "Saved as %s; %s" name
           (substitute-command-keys
            "\\<lifestream-view-mode-map>\\[lifestream-stream] opens saved streams")))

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

;;;; Around a time

(defun lifestream--time-at-point ()
  "Return the time of the line at point, or signal an error."
  (or (get-text-property (point) 'lifestream-time)
      (lifestream-doc-time (lifestream--document-at-point))))

(defun lifestream-around (time)
  "Show everything that was going on around TIME.
Interactively, TIME is that of the document or event at point.  Change the
interval with \\<lifestream-view-mode-map>\\[lifestream-around-more] and \\[lifestream-around-less]."
  (interactive (list (lifestream--time-at-point))
               lifestream-view-mode lifestream-history-mode)
  (when (> time (float-time))
    (user-error "This has not happened yet"))
  (let ((document (get-text-property (point) 'lifestream-document))
        (margin (* 60 lifestream-around-minutes)))
    (lifestream--show "*lifestream: around*" nil ""
                      (cons (- time margin) (+ time margin)))
    (when document
      (lifestream--goto-same document))))

(defun lifestream--goto-same (document)
  "Move to DOCUMENT if it is shown, at whatever time; else do not move."
  (let ((start (point)))
    (unless (and (car document) (lifestream--goto-document document))
      (goto-char start))))

(defun lifestream--scale-around (factor)
  "Multiply the interval shown by `lifestream-around' by FACTOR."
  (unless lifestream--around
    (user-error "Only after `lifestream-around'"))
  (pcase-let* ((`(,start . ,end) lifestream--around)
               (middle (/ (+ start end) 2))
               (margin (max 60 (* factor (/ (- end start) 2)))))
    (setq lifestream--around (cons (- middle margin) (+ middle margin)))
    (lifestream--refresh)))

(defun lifestream-around-more ()
  "Show a longer interval."
  (interactive nil lifestream-view-mode)
  (lifestream--scale-around 2))

(defun lifestream-around-less ()
  "Show a shorter interval."
  (interactive nil lifestream-view-mode)
  (lifestream--scale-around 0.5))

;;;; History of a document

(defvar-local lifestream--history-document nil
  "The document whose history is shown.")

(defconst lifestream--history-gap (* 30 60)
  "Events of the same sort that are this close, in seconds, share a line.")

(defvar-keymap lifestream-history-mode-map
  :parent special-mode-map
  "RET" #'lifestream-open
  "o"   #'lifestream-open-other-window
  "n"   #'next-line
  "p"   #'previous-line
  "a"   #'lifestream-around)

(define-derived-mode lifestream-history-mode special-mode "Lifestream-History"
  "Major mode for the history of a document.

\\{lifestream-history-mode-map}"
  :interactive nil
  (setq truncate-lines t)
  (setq-local revert-buffer-function #'lifestream--refresh-history)
  (hl-line-mode 1))

(defun lifestream--group-events (events)
  "Group EVENTS, a list of (TIME ACTION), latest first.
Return a list of (START END ACTION COUNT).  Do not group across days."
  (let (groups)
    (pcase-dolist (`(,time ,action) events)
      (let ((last (car groups)))
        (if (and last
                 (equal action (nth 2 last))
                 (<= (- (car last) time) lifestream--history-gap)
                 (= (time-to-days time) (time-to-days (car last))))
            (setf (car last) time
                  (nth 3 last) (1+ (nth 3 last)))
          (push (list time time action 1) groups))))
    (nreverse groups)))

(defun lifestream--refresh-history (&rest _)
  "Redraw the history in the current buffer."
  (lifestream--flush-quietly)
  (pcase-let* ((inhibit-read-only t)
               (line (line-number-at-pos))
               (doc lifestream--history-document)
               (id (lifestream-doc-id doc))
               (file (lifestream-doc-file doc))
               (title (lifestream-doc-title doc))
               (events (sqlite-select
                        (lifestream--db)
                        "SELECT time, action FROM events WHERE document = ?
                         ORDER BY time DESC"
                        (list id)))
               (day nil))
    (erase-buffer)
    (insert (propertize title 'face 'bold) "\n"
            (propertize (format "%s · %d events on %d days"
                                (abbreviate-file-name file)
                                (length events)
                                (length (delete-dups
                                         (mapcar (lambda (event)
                                                   (time-to-days (car event)))
                                                 events))))
                        'face 'lifestream-detail)
            "\n")
    (pcase-dolist (`(,start ,end ,action ,count) (lifestream--group-events events))
      (let ((heading (lifestream--day-heading (lifestream--make-doc :time start))))
        (unless (equal heading day)
          (insert "\n" (propertize heading 'face 'lifestream-day) "\n")
          (setq day heading)))
      (let ((from (format-time-string "%H:%M" start))
            (to (format-time-string "%H:%M" end))
            (point (point)))
        (insert "  " (string-pad (if (equal from to) from (concat from "–" to)) 13)
                action (if (> count 1) (format " ×%d" count) "") "\n")
        (put-text-property point (point) 'lifestream-time end)))
    (add-text-properties (point-min) (point-max)
                         (list 'lifestream-document doc))
    (goto-char (point-min))
    (forward-line (1- line))))

(defun lifestream-history ()
  "Show everything recorded about the document at point."
  (interactive nil lifestream-view-mode)
  (let ((doc (lifestream--document-at-point)))
    (unless (lifestream-doc-id doc)
      (user-error "Lifestream does not store this, so there is no history"))
    (pop-to-buffer "*lifestream: history*")
    (lifestream-history-mode)
    (setq lifestream--history-document doc)
    (lifestream--refresh-history)
    (goto-char (point-min))
    (forward-line 4)))

;;;; Consult

(defcustom lifestream-consult-buffer t
  "Whether `consult-buffer' offers the documents that were used recently.
This works while `lifestream-mode' is on."
  :type 'boolean)

(with-eval-after-load 'consult
  (require 'lifestream-consult nil t))

;;;; Opening documents

(defun lifestream--current-file (doc)
  "Return the current file name of DOC."
  (pcase-let* ((file (lifestream-doc-file doc))
               (`(,provider . ,id)
                (lifestream--parse-key (lifestream-doc-key doc)))
               (locate (and provider (lifestream-provider-locate provider))))
    (cond ((file-exists-p file) file)
          ((and locate (funcall locate id)))
          (t (user-error "No longer exists: %s" (abbreviate-file-name file))))))

(defun lifestream--open (doc display)
  "Open DOC, showing its buffer with function DISPLAY."
  (pcase-let* ((file (lifestream-doc-file doc))
               (`(,provider . ,id)
                (lifestream--parse-key (lifestream-doc-key doc)))
               (open (and provider (lifestream-provider-open provider)))
               (result (and open (funcall open id file))))
    (cond ((bufferp result) (funcall display result))
          ((markerp result)
           (funcall display (marker-buffer result))
           (unless (<= (point-min) result (point-max)) (widen))
           (goto-char result))
          ((not result)
           (funcall display
                    (find-file-noselect (lifestream--current-file doc)))))))

(defun lifestream-open ()
  "Open the document at point."
  (interactive nil lifestream-view-mode lifestream-history-mode)
  (lifestream--open (lifestream--document-at-point) #'pop-to-buffer-same-window))

(defun lifestream-open-other-window ()
  "Open the document at point in another window."
  (interactive nil lifestream-view-mode lifestream-history-mode)
  (lifestream--open (lifestream--document-at-point)
                    #'switch-to-buffer-other-window))

(declare-function org-read-date "org")

(defun lifestream-goto-date (time)
  "Show the stream as it was at the end of the day of TIME.
If that day is in the future, show the future up to that day."
  (interactive (list (progn (require 'org)
                            (org-read-date nil t nil "Stream as of: ")))
               lifestream-view-mode)
  (let ((days (- (time-to-days time) (time-to-days nil))))
    (setq lifestream--around nil)
    (if (> days 0)
        (progn
          (setq lifestream--as-of nil
                lifestream--future-days days
                lifestream--future-cache nil)
          (lifestream--refresh t)
          (goto-char (point-min)))
      (setq lifestream--as-of (- (lifestream--day-start (1+ days)) 0.001)
            lifestream--limit lifestream-page-size)
      (lifestream--refresh t))))

(defun lifestream-goto-now ()
  "Return to the present."
  (interactive nil lifestream-view-mode)
  (setq lifestream--as-of nil
        lifestream--around nil
        lifestream--limit lifestream-page-size)
  (lifestream--refresh t))

(defun lifestream-toggle-future ()
  "Show or hide the future."
  (interactive nil lifestream-view-mode)
  (setq lifestream--future-days (and (not lifestream--future-days)
                                     (or lifestream-future-days 14))
        lifestream--future-cache nil)
  (lifestream--refresh t))

(defun lifestream-more ()
  "Show more, older documents."
  (interactive nil lifestream-view-mode)
  (cl-incf lifestream--limit lifestream-page-size)
  (lifestream--refresh))

(defun lifestream-toggle-visits ()
  "Show or hide documents that were only visited."
  (interactive nil lifestream-view-mode)
  (setq lifestream--visits
        (and (not lifestream--visits) (or lifestream-show-visits 'dim)))
  (lifestream--refresh))

(defcustom lifestream-snooze-hour 9
  "Hour of the day when snoozed documents come back, if you give no time."
  :type '(integer :tag "Hour"))

(defvar org-time-was-given)
(defvar org-read-date-prefer-future)

(defun lifestream--read-snooze-time ()
  "Read when a document is to come back, and return (TIME ALL-DAY).
TIME is a float.  ALL-DAY is non-nil if only a date was given."
  (require 'org)
  (let* ((org-time-was-given nil)
         (org-read-date-prefer-future t)
         (time (org-read-date nil t nil "Bring back on: "
                              (lifestream--day-start 1))))
    (if org-time-was-given
        (list (float-time time) nil)
      (let ((day (decode-time time)))
        (setf (decoded-time-second day) 0
              (decoded-time-minute day) 0
              (decoded-time-hour day) lifestream-snooze-hour
              (decoded-time-dst day) -1
              (decoded-time-zone day) nil)
        (list (float-time (encode-time day)) t)))))

(defun lifestream--delete-reminder (id)
  "Delete the future reminder of the document with ID, if there is one."
  (sqlite-execute (lifestream--db)
                  "DELETE FROM events
                   WHERE document = ? AND action = 'reminder' AND time > ?"
                  (list id (float-time))))

(defun lifestream-snooze (time &optional all-day)
  "Bring the document at point back to the top of the stream at TIME.
Until then, it is also shown in the future.  There is one reminder per
document, so this moves an earlier one.  To cancel it, use
\\<lifestream-view-mode-map>\\[lifestream-forget] there.

Org entries that are not done are scheduled in their file instead.

ALL-DAY means that only the day of TIME was chosen."
  (interactive (progn (lifestream--check-snooze (lifestream--document-at-point))
                      (lifestream--read-snooze-time))
               lifestream-view-mode)
  (let* ((doc (lifestream--document-at-point))
         (parsed (lifestream--parse-key (lifestream-doc-key doc)))
         (snooze (and (car parsed) (lifestream-provider-snooze (car parsed))))
         (now (float-time))
         result)
    (lifestream--check-snooze doc)
    (unless (or (> time now)
                (and snooze all-day (>= time (lifestream--day-start 0))))
      (user-error "That is in the past: %s" (format-time-string "%F %H:%M" time)))
    (when snooze
      (setq result (funcall snooze (cdr parsed) (lifestream-doc-file doc) (lifestream-doc-kind doc)
                            time all-day)))
    (cond ((eq result t))
          ((> time now)
           (lifestream--store-reminder doc time)
           (unless result
             (message "Back on %s: %s" (format-time-string "%a %d %b, %H:%M" time)
                      (lifestream-doc-title doc))))
          ((not result) (user-error "That is in the past")))
    (setq lifestream--future-cache nil)
    (lifestream--refresh)))

(defun lifestream--store-reminder (doc time)
  "Store a reminder of DOC at TIME, instead of an earlier one."
  (let* ((key (lifestream-doc-key doc))
         (key (if (consp key)
                  (format "%s:%s" (lifestream-provider-name (car key))
                          (cdr key))
                key)))
    (lifestream--flush)
    (lifestream--call-in-transaction
     (lambda ()
       (when-let* ((id (caar (sqlite-select
                              (lifestream--db)
                              "SELECT id FROM documents WHERE key = ?"
                              (list key)))))
         (lifestream--delete-reminder id))
       (lifestream--store time "reminder" (list :key key
                                                :kind (lifestream-doc-kind doc)
                                                :file (lifestream-doc-file doc)
                                                :title (lifestream-doc-title doc)))))))

(defun lifestream--check-snooze (doc)
  "Signal an error if DOC cannot be snoozed."
  (pcase-let ((`(,provider . ,id) (lifestream--parse-key (lifestream-doc-key doc))))
    (when (and (null (lifestream-doc-id doc))
               (not (and provider (lifestream-provider-snooze provider)))
               (or (not (stringp id))
                   (lifestream-doc-overdue doc)
                   (> (lifestream-doc-time doc) (float-time))))
      (user-error "This already has a date; change it where it comes from"))))

(defun lifestream-forget ()
  "Delete the history of the document at point.
On a reminder made with `lifestream-snooze', delete only that.
The file itself is not touched.  To keep a file from being recorded
again, add it to `lifestream-exclude'."
  (interactive nil lifestream-view-mode)
  (if (lifestream--reminder-p (lifestream--document-at-point))
      (lifestream--forget-reminder (lifestream--document-at-point))
    (lifestream--forget (lifestream--document-at-point))))

(defun lifestream--forget-reminder (doc)
  "Ask, and delete the reminder of DOC."
  (when (y-or-n-p (format "Cancel the reminder for %s? " (lifestream-doc-title doc)))
    (lifestream--delete-reminder (lifestream-doc-id doc))
    ;; It may have been stored only for the reminder.
    (sqlite-execute (lifestream--db)
                    "DELETE FROM documents WHERE id = ? AND NOT EXISTS
                     (SELECT 1 FROM events WHERE document = documents.id)"
                    (list (lifestream-doc-id doc)))
    (lifestream--refresh)))

(defun lifestream--forget (doc)
  "Ask, and delete the history of DOC."
  (let ((id (lifestream-doc-id doc))
        (key (lifestream-doc-key doc))
        (file (lifestream-doc-file doc))
        (title (lifestream-doc-title doc)))
    (unless id
      (user-error "Lifestream does not store this, so it cannot forget it"))
    (when (y-or-n-p (format "Forget the history of %s? " title))
      ;; A queued event would bring the document back.
      (lifestream--flush)
      (lifestream--call-in-transaction
       (lambda ()
         (sqlite-execute lifestream--db
                         "DELETE FROM events WHERE document = ?" (list id))
         (sqlite-execute lifestream--db
                         "DELETE FROM documents WHERE id = ?" (list id))))
      (remhash file lifestream--last-seen)
      (remhash key lifestream--last-seen)
      (lifestream--refresh))))

(provide 'lifestream)
;;; lifestream.el ends here
