;;; wingman-core.el --- Dispatch, control and timeline for Wingman  -*- lexical-binding: t; -*-

;;; Commentary:

;; Everything an agent does goes through `wingman-dispatch', as an
;; asynchronous operation on a `wingman-call'.  This file knows nothing
;; about MCP: a transport passes a tool name, arguments and a callback.
;;
;; A call either finishes, or is reported as "not executed" and never
;; runs afterwards.  That is what makes pausing and taking over safe.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'project)
(require 'pulse)
(require 'subr-x)

(defvar auto-insert)

(defgroup wingman nil
  "Pair programming with an agent inside Emacs."
  :group 'tools)

(defcustom wingman-directory (locate-user-emacs-file "var/wingman/")
  "Directory for the socket and the timeline logs."
  :type 'directory)

(defcustom wingman-pacing 'watch
  "How the agent's work is paced.
`watch' plays edits and commands at a readable speed.  `step' also
waits for `wingman-step' before each edit or command.  `fast' runs
without previews and without following."
  :type '(choice (const watch) (const step) (const fast)))

(defcustom wingman-window-fraction 0.4
  "Share of the frame given to the agent's window."
  :type 'number)

(defcustom wingman-window-min-columns 90
  "Columns the user must keep for the agent's window to go to the right."
  :type 'integer)

(defcustom wingman-hold-timeout 50
  "Seconds a call may wait for the user before it is given up.
Keep this below the tool timeout of the agent."
  :type 'number)

(defcustom wingman-private-file-regexp
  (rx (or "/.ssh/" "/.gnupg/" "/.git/" "/.authinfo" "/.netrc" "/.password-store/"
          "/id_rsa" "/id_ed25519" "/auth.json" "/credentials"
          (seq "/.env" (or eos "."))
          (seq "." (or "gpg" "pem" "key" "p12" "age") eos)))
  "Files whose expanded name matches this are never shown to the agent."
  :type 'regexp)

(defface wingman-cursor '((t :background "#c678dd" :foreground "white"))
  "The position of the agent.")
(defface wingman-added '((t :inherit diff-added :extend t))
  "Text the agent is about to insert.")
(defface wingman-removed '((t :inherit diff-removed :strike-through t))
  "Text the agent is about to delete.")
(defface wingman-narration '((t :inherit mode-line-emphasis))
  "What the agent says it is doing.")

;;;; State

(cl-defstruct wingman-call
  id client root name kind args callback reason fn
  entry                                 ; its timeline entry
  timer                                 ; gives up waiting for the user
  cancel                                ; function undoing a pending state
  approve                               ; function run by `wingman-step'
  done)

(cl-defstruct wingman-entry
  time name reason summary (status 'running) marker buffer output)

(defvar wingman--state 'running "One of `running', `paused' or `taken'.")
(defvar wingman--follow t "Non-nil to show what the agent is working on.")
(defvar wingman--closed nil
  "Non-nil once the user closed the agent's window, until the next write call.")
(defvar wingman--held nil "Calls waiting for the user to continue, oldest first.")
(defvar wingman--queue nil "Write calls waiting for `wingman--current'.")
(defvar wingman--current nil "The write call now being carried out.")
(defvar wingman--events nil "What the user did since the last reply, newest first.")
(defvar wingman--timeline nil "Timeline entries, newest first.")
(defvar wingman--tools nil "Alist from tool names to plists.")
(defvar wingman--roots nil "Projects in which agents have worked.")
(defvar wingman--cursor nil "Overlay marking the position of the agent.")
(defvar-local wingman-shell--root nil "The project of a shared shell.")
(defvar wingman--included nil "Buffers the user has explicitly shared.")
(defvar wingman--excluded nil "Buffers the user has explicitly hidden.")
(defvar wingman-before-reply-functions nil
  "Functions called without arguments before events are attached to a reply.")

;;;; Slow mode

(defcustom wingman-slow-factor 4
  "How many times slower previews are in `wingman-slow-mode'."
  :type 'number)

(defcustom wingman-slow-pause 4
  "Seconds to look at each step of the agent in `wingman-slow-mode'."
  :type 'number)

(defvar wingman--pause-timer nil "Ends the pause after a step in `wingman-slow-mode'.")

(define-minor-mode wingman-slow-mode
  "Let the agent work slowly enough to learn from it.
It does one thing at a time, reading and searching included, and pauses
after each for `wingman-slow-pause'; \\[wingman-step] ends the pause.
Previews are slower by `wingman-slow-factor'."
  :global t
  (if wingman-slow-mode
      (when (eq wingman-pacing 'fast) (setq wingman-pacing 'watch))
    (wingman--end-pause))
  (force-mode-line-update t))

(defun wingman-delay (seconds)
  "Return SECONDS, or more in `wingman-slow-mode'."
  (if wingman-slow-mode (* seconds wingman-slow-factor) seconds))

(defun wingman--end-pause ()
  "Let the next call run now.  Return nil if there was no pause."
  (when (timerp wingman--pause-timer)
    (cancel-timer wingman--pause-timer)
    (setq wingman--pause-timer nil wingman--current nil)
    (wingman--run-queue)
    t))

;;;; Events

(defun wingman-notice (root format &rest args)
  "Tell the agent working in ROOT something with its next result."
  (push (cons root (concat (format-time-string "%T ") (apply #'format format args)))
        wingman--events))

(defun wingman-event (root format &rest args)
  "Tell the agent working in ROOT about something the user did."
  (apply #'wingman-notice root (concat "the user " format) args))

(defun wingman--take-events (root)
  "Remove the events for ROOT and return their texts, oldest first."
  (let (mine others)
    (dolist (event wingman--events)     ; Newest first.
      (if (equal (car event) root)
          (push (cdr event) mine)
        (push event others)))
    (setq wingman--events (nreverse others))
    mine))

(defun wingman--root-here ()
  "Return the project of an agent to which the current buffer belongs, or nil."
  (or wingman-shell--root
      (let ((place (or buffer-file-name default-directory)))
        ;; The innermost, if projects are nested.
        (car (sort (cl-remove-if-not (lambda (root) (file-in-directory-p place root)) wingman--roots)
                   (lambda (a b) (> (length a) (length b))))))))

(defun wingman--addressee ()
  "Return the project whose agent the user is talking to, asking if unclear."
  (cond ((wingman--root-here))
        ((null wingman--roots) (user-error "No agent has worked here yet"))
        ((null (cdr wingman--roots)) (car wingman--roots))
        (t (completing-read "To the agent in: " wingman--roots nil t))))

;;;; Tools

(defmacro wingman-deftool (name kind params doc arglist &rest body)
  "Define the tool NAME of KIND, `read', `write' or `control'.
Write calls run one at a time, and never while the user has control.
PARAMS is a list of (NAME TYPE DOC [:optional]).  ARGLIST binds the
call.  BODY must call `wingman-done' or `wingman-fail', now or later."
  (declare (indent 4) (doc-string 4))
  `(setf (alist-get ,name wingman--tools nil nil #'equal)
         (list :kind ',kind :params ',params :doc ,doc
               :fn (lambda ,arglist ,@body))))

(defun wingman-arg (call name &optional default)
  "Return argument NAME, a symbol, of CALL, or DEFAULT."
  (let ((value (alist-get name (wingman-call-args call))))
    (if (memq value '(nil :null)) default (if (eq value :false) nil value))))

(defun wingman--check-args (params args)
  "Return what is wrong with ARGS according to PARAMS, or nil."
  (cl-loop for (name type _doc optional) in params
           for cell = (assq name args)
           for value = (cdr cell)
           thereis (cond ((memq value '(nil :null))
                          (unless optional (format "missing argument `%s'" name)))
                         ((not (pcase type
                                 ('string (stringp value))
                                 ('integer (integerp value))
                                 ('boolean (memq value '(t :false)))))
                          (format "argument `%s' must be of type %s" name type)))))

(defun wingman-dispatch (name args root client callback)
  "Carry out tool NAME with ARGS, an alist, for CLIENT working in ROOT.
CALLBACK receives a string and whether it is an error.  Return the
`wingman-call', or nil if it was refused at once."
  (let* ((tool (alist-get name wingman--tools nil nil #'equal))
         (problem (if tool
                      (wingman--check-args
                       (cons '(reason string "") (plist-get tool :params)) args)
                    (format "unknown tool %s" name))))
    (if problem
        (progn (funcall callback problem t) nil)
      (let* ((reason (alist-get 'reason args))
             (entry (make-wingman-entry :time (current-time) :name name :reason reason))
             (call (make-wingman-call
                    :client client :root root :name name :args args
                    :kind (plist-get tool :kind) :fn (plist-get tool :fn)
                    :callback callback :reason reason :entry entry)))
        (push entry wingman--timeline)
        (cl-pushnew root wingman--roots :test #'equal)
        (wingman--admit call)
        call))))

(defun wingman--admit (call)
  "Run CALL now, or keep it until it may run."
  (let ((write (eq (wingman-call-kind call) 'write)))
    (cond
     ((wingman-call-done call))
     ((eq (wingman-call-kind call) 'control) (wingman--run call))
     ((and write (eq wingman--state 'taken))
      (wingman-fail call "Not executed: the user has taken over.  Stop, and wait until they hand back."))
     ((eq wingman--state 'paused)
      (wingman--append-to 'wingman--held call)
      (wingman-wait call "Not executed: the user has paused you.  Try again when they say so.")
      (wingman--narrate call "waiting, paused"))
     ((and (or write wingman-slow-mode) wingman--current)
      (wingman--append-to 'wingman--queue call)
      (wingman-wait call (if wingman-slow-mode
                             "Not executed: the user has slowed you down, and earlier steps took too long.  Try again, with fewer calls at once."
                           "Not executed: another operation is still in progress.")))
     (t (when (or write wingman-slow-mode) (setq wingman--current call))
        (wingman--run call)))))

(defun wingman--append-to (var call)
  (set var (append (symbol-value var) (list call))))

(defun wingman-wait (call message)
  "Fail CALL with MESSAGE if it is still waiting after `wingman-hold-timeout'."
  (wingman--stop-waiting call)
  (setf (wingman-call-timer call)
        (run-at-time wingman-hold-timeout nil #'wingman-fail call message)))

(defun wingman--stop-waiting (call)
  (when (wingman-call-timer call)
    (cancel-timer (wingman-call-timer call))
    (setf (wingman-call-timer call) nil)))

(defmacro wingman-guard (call &rest body)
  "Run BODY, turning errors into the failure of CALL.
Nothing in BODY may prompt: that would steal the user's keyboard."
  (declare (indent 1))
  `(condition-case err
       (let ((inhibit-interaction t)) ,@body)
     (inhibited-interaction
      (wingman-fail ,call "Emacs wanted to ask the user a question, so this was stopped.  Ask them to do it."))
     (error (wingman-fail ,call (error-message-string err)))))

(defun wingman--run (call)
  (wingman--stop-waiting call)
  (when (eq (wingman-call-kind call) 'write) (setq wingman--closed nil))
  (wingman--narrate call)
  (wingman-guard call (funcall (wingman-call-fn call) call)))

(defun wingman-later (call seconds function &rest args)
  "Apply FUNCTION to ARGS after SECONDS, unless CALL is done by then."
  (run-at-time seconds nil
               (lambda ()
                 (unless (wingman-call-done call)
                   (wingman-guard call (apply function args))))))

(defun wingman-done (call text) (wingman--finish call text nil))
(defun wingman-fail (call text) (wingman--finish call text t))

(defun wingman--finish (call text error)
  "Reply to CALL with TEXT, once."
  (unless (wingman-call-done call)
    (setf (wingman-call-done call) t)
    (wingman--stop-waiting call)
    (setq wingman--held (delq call wingman--held)
          wingman--queue (delq call wingman--queue))
    (when-let* ((cancel (wingman-call-cancel call)))
      (with-demoted-errors "Wingman: %S" (funcall cancel)))
    (let ((entry (wingman-call-entry call)))
      (when (eq (wingman-entry-status entry) 'running)
        (setf (wingman-entry-status entry) (if error 'failed 'ok)))
      (when error (setf (wingman-entry-output entry) text))
      (wingman--log entry))
    (wingman-release call)
    (with-demoted-errors "Wingman: %S"
      (run-hooks 'wingman-before-reply-functions))
    (let ((events (wingman--take-events (wingman-call-root call))))
      (funcall (wingman-call-callback call)
               (if events
                   (concat text "\n\n[Meanwhile]\n- "
                           (string-join events "\n- "))
                 text)
               error))
    (force-mode-line-update t)))

(defun wingman-release (call)
  "Let other write calls run, though CALL may still await its result."
  (when (eq wingman--current call)
    (if wingman-slow-mode
        ;; Keep others waiting while the user looks at this one.  A shell
        ;; command comes here again when it ends, and its output counts.
        (progn
          (setf (wingman-call-approve call) nil)
          (when (timerp wingman--pause-timer) (cancel-timer wingman--pause-timer))
          (setq wingman--pause-timer
                (run-at-time wingman-slow-pause nil #'wingman--end-pause)))
      (setq wingman--current nil)
      (run-at-time 0 nil #'wingman--run-queue))))

(defun wingman--run-queue ()
  (while (and wingman--queue (not wingman--current))
    (wingman--admit (pop wingman--queue))))

(defun wingman-cancel (call)
  "Drop CALL because the agent no longer wants it."
  (wingman-fail call "Cancelled."))

;;;; Narration and display

(defun wingman--short (string &optional width)
  (truncate-string-to-width
   (string-replace "\n" " ⏎ " (string-trim (or string ""))) (or width 70) nil nil "…"))

(defun wingman--narrate (call &optional extra)
  "Show why CALL is made in the window of the agent, and EXTRA."
  (let ((text (concat " ✈ " (wingman--short (wingman-call-reason call) 150)
                      (when extra (format "  [%s]" extra)))))
    (with-demoted-errors "Wingman cannot narrate: %S"
      (when-let* ((window (wingman--window)))
        (set-window-parameter window 'header-line-format
                              (string-replace "%" "%%" (propertize text 'face 'wingman-narration)))))
    (when (and wingman--follow (not (minibufferp (window-buffer (selected-window)))))
      (let (message-log-max) (message "%s" text)))))

(defun wingman-hint (command)
  "Describe COMMAND with the key the user has for it."
  (let ((keys (where-is-internal command nil t)))
    (if keys (format "%s (%s)" command (key-description keys)) (format "M-x %s" command))))

;; The agent has one side window.  Emacs keeps side windows at the edge
;; of the frame, out of the way of \[delete-other-windows], splitting and
;; `display-buffer'.  The window is known by a parameter which is saved in
;; window configurations, so it is recognized after they are restored.

(dolist (parameter '(wingman delete-window no-delete-other-windows))
  (setf (alist-get parameter window-persistent-parameters) 'writable))

(defun wingman--window ()
  "Return the agent's window on a visible frame, or nil."
  (cl-some (lambda (frame) (window-with-parameter 'wingman t frame))
           (cons (selected-frame) (visible-frame-list))))

(defun wingman--side ()
  "Return the side of the frame which has room for the agent."
  (let ((columns (round (* wingman-window-fraction (frame-width)))))
    (if (and (>= columns 60) (>= (- (frame-width) columns) wingman-window-min-columns))
        'right
      'bottom)))

(defun wingman--make-window (buffer)
  "Show BUFFER in a new side window for the agent and return the window.
Return nil where it would be in the way."
  (unless (or (active-minibuffer-window) (frame-parent)
              (frame-initial-p (selected-frame)))
    (let ((side (wingman--side)))
      (display-buffer-in-side-window
       buffer
       `((side . ,side) (slot . 0) (dedicated . side)
         (,(if (eq side 'right) 'window-width 'window-height) . ,wingman-window-fraction)
         (preserve-size . ,(if (eq side 'right) '(t . nil) '(nil . t)))
         (window-parameters . ((wingman . t) (no-delete-other-windows . t)
                               (delete-window . wingman--window-closed))))))))

(defun wingman--delete-window (window)
  (let ((ignore-window-parameters t)) (delete-window window)))

(defun wingman--window-closed (window)
  "Delete WINDOW for the user, until the agent changes or runs something."
  (wingman--delete-window window)
  (setq wingman--closed t)
  (message "Closed until the agent's next edit or command; %s toggles following"
           (wingman-hint 'wingman-toggle-follow)))

(defun wingman-show (buffer &optional position)
  "Show POSITION in BUFFER in the agent's window if following.
Return the window, or nil if nothing was shown.  No failure to show
something may stop the operation itself."
  (with-demoted-errors "Wingman cannot show its work: %S"
    (when position (wingman--move-cursor buffer position))
    (when (and wingman--follow (not wingman--closed) (not (eq wingman-pacing 'fast)))
      (let ((window (or (wingman--window) (wingman--make-window buffer))))
        ;; While the user is in there, leave it as it is.
        (when (and window (not (memq window (list (selected-window) (minibuffer-selected-window)))))
          (unless (eq (window-buffer window) buffer)
            (set-window-dedicated-p window nil)
            (set-window-buffer window buffer)
            (set-window-dedicated-p window 'side))
          (when position
            (set-window-point window position)
            (unless (pos-visible-in-window-p position window)
              (with-current-buffer buffer
                (save-excursion
                  (goto-char position)
                  (forward-line (- (/ (window-body-height window) 3)))
                  (set-window-start window (point))))))
          window)))))

(defun wingman--move-cursor (buffer position)
  (unless (overlayp wingman--cursor)
    (setq wingman--cursor (make-overlay 1 1 buffer))
    (overlay-put wingman--cursor 'before-string (propertize "▎" 'face 'wingman-cursor)))
  (move-overlay wingman--cursor position position buffer))

(defun wingman-flash (buffer beg end)
  "Briefly highlight BEG to END in BUFFER."
  (when (and (get-buffer-window buffer 'visible) (not (eq wingman-pacing 'fast)))
    (with-current-buffer buffer (pulse-momentary-highlight-region beg end))))

;;;; Boundaries

(defun wingman--file-allowed-p (file root)
  "Whether FILE belongs to ROOT and is not private."
  (let ((file (file-truename file)) (case-fold-search t))
    (and (file-in-directory-p file (file-truename root))
         (not (string-match-p wingman-private-file-regexp file)))))

(defun wingman-allowed-p (buffer root)
  "Whether an agent working in ROOT may see BUFFER."
  (with-current-buffer buffer
    (cond ((memq buffer wingman--excluded) nil)
          ((memq buffer wingman--included) t)
          (buffer-file-name (wingman--file-allowed-p buffer-file-name root))
          ((derived-mode-p 'help-mode) t)
          ((derived-mode-p 'wingman-shell-mode) (equal wingman-shell--root root))
          ((derived-mode-p 'compilation-mode)
           (file-in-directory-p default-directory root)))))

(defun wingman-resolve (call name &optional create)
  "Return the buffer called NAME, or visiting it, that CALL may use.
Visit the file if needed; with CREATE, it need not exist."
  (let* ((root (wingman-call-root call))
         (file (expand-file-name name root))
         (buffer (or (get-buffer name) (find-buffer-visiting file))))
    (cond
     (buffer
      (unless (wingman-allowed-p buffer root)
        (error "%s is private or outside the project; the user can share it with M-x wingman-include-buffer" name))
      buffer)
     ((not (wingman--file-allowed-p file root))
      (error "%s is private or outside the project %s" name root))
     ((file-directory-p file) (error "%s is a directory" name))
     ((or (file-exists-p file)
          (and create (file-directory-p (file-name-directory file))))
      (let ((enable-local-variables :safe) (auto-insert nil))
        (find-file-noselect file)))
     (t (error "No buffer or file %s" name)))))

(defun wingman-include-buffer ()
  "Share the current buffer with the agent."
  (interactive)
  (setq wingman--excluded (delq (current-buffer) wingman--excluded))
  (cl-pushnew (current-buffer) wingman--included)
  (message "Shared with the agent"))

(defun wingman-exclude-buffer ()
  "Hide the current buffer from the agent."
  (interactive)
  (setq wingman--included (delq (current-buffer) wingman--included))
  (cl-pushnew (current-buffer) wingman--excluded)
  (message "Hidden from the agent"))

;;;; Control

(defun wingman--set-state (state)
  (setq wingman--state state)
  (force-mode-line-update t))

(defun wingman-pause ()
  "Hold every new operation.  A running process keeps running."
  (interactive)
  (wingman--set-state 'paused)
  (message "Wingman paused"))

(defun wingman-continue ()
  "Let the agent go on."
  (interactive)
  (when (eq wingman--state 'taken)
    (user-error "You have control; use `wingman-hand-back'"))
  (wingman--set-state 'running)
  (let ((calls wingman--held))
    (setq wingman--held nil)
    (mapc #'wingman--admit calls)))

(defun wingman-step ()
  "Approve what the agent is waiting to do, or let one held call run."
  (interactive)
  (cond
   ((and wingman--current (wingman-call-approve wingman--current))
    (let ((approve (wingman-call-approve wingman--current)))
      (setf (wingman-call-approve wingman--current) nil)
      (funcall approve)))
   ((wingman--end-pause))
   (wingman--held
    (let ((wingman--state 'running)) (wingman--admit (pop wingman--held))))
   (t (message "Nothing is waiting"))))

(defun wingman-reject (why)
  "Refuse what the agent is waiting to do, and say WHY."
  (interactive "sWhy (may be empty): ")
  (let ((call (or (and wingman--current (wingman-call-approve wingman--current) wingman--current)
                  (car wingman--held))))
    (unless call (user-error "Nothing is waiting"))
    (wingman-fail call (concat "Not executed: the user rejected this."
                               (unless (string-empty-p why) (concat "  They say: " why))))))

(defun wingman-toggle-follow ()
  "Toggle showing what the agent is working on, in a window of its own."
  (interactive)
  (setq wingman--follow (or wingman--closed (not wingman--follow))
        wingman--closed nil)
  (when-let* (((not wingman--follow)) (window (wingman--window)))
    (wingman--delete-window window))
  (message "Wingman: %s" (if wingman--follow "following" "not following")))

(defun wingman-set-pacing (pacing)
  "Set `wingman-pacing' to PACING."
  (interactive (list (intern (completing-read "Pacing: " '("watch" "step" "fast") nil t))))
  (setq wingman-pacing pacing)
  (force-mode-line-update t))

(defun wingman-note (text)
  "Leave the note TEXT for the agent, pointing at the current place."
  (interactive "sNote to the agent: ")
  (wingman-event (wingman--addressee) "note%s: %s"
                 (if buffer-file-name
                     (format " at %s:%d%s" (abbreviate-file-name buffer-file-name)
                             (line-number-at-pos)
                             (if (use-region-p)
                                 (format " on %S" (buffer-substring-no-properties
                                                   (region-beginning) (region-end)))
                               ""))
                   "")
                 text))

;;;; Timeline

(defun wingman--log (entry)
  "Append ENTRY to the log of today.  Text that was read is not logged."
  (with-demoted-errors "Wingman log: %S"
    (let ((dir (expand-file-name "timeline/" wingman-directory))
          (marker (wingman-entry-marker entry)))
      (with-file-modes #o700 (make-directory dir t))
      (with-file-modes #o600
        (let ((coding-system-for-write 'utf-8) (inhibit-message t))
          (write-region
           (concat (json-encode
                    `((time . ,(format-time-string "%FT%T%z" (wingman-entry-time entry)))
                      (tool . ,(wingman-entry-name entry))
                      (reason . ,(wingman-entry-reason entry))
                      (summary . ,(wingman-entry-summary entry))
                      (status . ,(format "%s" (wingman-entry-status entry)))
                      (file . ,(and marker (marker-buffer marker)
                                    (buffer-file-name (marker-buffer marker))))))
                   "\n")
           nil (expand-file-name (format-time-string "%F.jsonl") dir) 'append 'quiet))))))

(defun wingman-describe (call summary &optional buffer position)
  "Record what CALL does as SUMMARY, at POSITION in BUFFER."
  (let ((entry (wingman-call-entry call)))
    (setf (wingman-entry-summary entry) summary)
    (when buffer
      (setf (wingman-entry-marker entry)
            (with-current-buffer buffer (copy-marker (or position (point-min))))))))

(defvar-keymap wingman-timeline-mode-map
  "n" #'next-line
  "p" #'previous-line
  "RET" #'wingman-timeline-visit)

(define-derived-mode wingman-timeline-mode tabulated-list-mode "Timeline"
  "What the agent has read, run and changed."
  (setq tabulated-list-format [("Time" 9 t) ("Tool" 12 t) ("Status" 8 t) ("What" 50 nil) ("Why" 0 nil)])
  (add-hook 'tabulated-list-revert-hook #'wingman--timeline-fill nil t)
  (tabulated-list-init-header))

(defun wingman--timeline-fill ()
  (setq tabulated-list-entries
        (cl-loop for e in (reverse wingman--timeline)
                 collect (list e (vector (format-time-string "%T" (wingman-entry-time e))
                                         (string-remove-prefix "emacs_" (wingman-entry-name e))
                                         (format "%s" (wingman-entry-status e))
                                         (wingman--short (wingman-entry-summary e) 50)
                                         (wingman--short (wingman-entry-reason e) 200))))))

(defun wingman-timeline ()
  "Show everything the agent did, including what it read."
  (interactive)
  (with-current-buffer (get-buffer-create "*wingman-timeline*")
    (wingman-timeline-mode)
    (wingman--timeline-fill)
    (tabulated-list-print)
    (goto-char (point-max))
    (forward-line -1)
    (pop-to-buffer (current-buffer))))

(defun wingman-timeline-visit ()
  "Show the output or the place of the entry at point.  Nothing is run again."
  (interactive)
  (let* ((entry (tabulated-list-get-id))
         (marker (and entry (wingman-entry-marker entry))))
    (cond ((null entry) (user-error "No entry here"))
          ((wingman-entry-output entry)
           (with-help-window "*wingman-output*"
             (princ (format "%s\n\n%s" (or (wingman-entry-summary entry) "")
                            (wingman-entry-output entry)))))
          ((and marker (marker-buffer marker))
           (pop-to-buffer (marker-buffer marker))
           (goto-char marker))
          (t (user-error "The buffer is gone")))))

(provide 'wingman-core)
;;; wingman-core.el ends here
