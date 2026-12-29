;;; wingman-shell.el --- A shell shared by user and agent  -*- lexical-binding: t; -*-

;;; Commentary:

;; A comint buffer running bash.  Comint keeps the pending command as
;; ordinary text, so the user can edit it before it is sent, and typing
;; there is all it takes to stop it from being sent by itself.
;;
;; The prompt reports the exit status with an OSC 133 sequence, for the
;; user's commands as well as the agent's.

;;; Code:

(require 'wingman-core)
(require 'shell)
(require 'ansi-color)

(defcustom wingman-shell-delay 1.2
  "Seconds a command stays at the prompt before it is sent."
  :type 'number
  :group 'wingman)

(defcustom wingman-shell-max-output 12000
  "The most characters of output given to the agent at once."
  :type 'integer
  :group 'wingman)

(defcustom wingman-shell-confirm-regexp
  (rx (or (seq bow "rm" (+ " ") (* nonl) "-" (* alpha) (any "rRf"))
          (seq bow "git" (+ " ") (* nonl)
               (or "push" "reset --hard" "clean" "checkout --" "restore" "branch -D"
                   "stash drop" "stash clear" "filter-branch"))
          (seq bow (or "sudo" "doas" "dd" "shred" "shutdown" "reboot" "truncate") eow)
          (seq bow "mkfs")
          (seq bow "find" eow (* nonl) (or "-delete" "-exec"))
          (seq bow (or "chmod" "chown") (+ " ") "-" (* alpha) "R")
          (seq bow (or "curl" "wget") eow (* nonl) "|" (* " ") (? "sudo ") (or "sh" "bash" "zsh") eow)
          (seq ">" (* " ") (or "/etc/" "/dev/sd" "/usr/" "/boot/"))))
  "Commands matching this wait for the user, whatever the pacing."
  :type 'regexp
  :group 'wingman)

(defcustom wingman-shell-refuse-regexp
  (rx (or (seq bow "sed" eow (* nonl) (or (seq " -" (* (any "a-zA-Z")) "i") "--in-place"))
          (seq bow "perl" (* nonl) " -" (* alpha) "i")
          (seq bow (or "cat" "tee") eow (* nonl) "<<" )))
  "Commands matching this would edit files behind the user's back.
This catches habits.  It is not a security boundary."
  :type 'regexp
  :group 'wingman)

(defcustom wingman-shell-readers '("cat" "bat" "batcat" "head" "tail" "sed" "nl" "less" "more" "read")
  "Programs refused on files of the project, which the agent should open.
\"read\" is the one of rtk."
  :type '(repeat string)
  :group 'wingman)

(defface wingman-shell-staged '((t :inherit highlight))
  "A command of the agent which has not been sent yet."
  :group 'wingman)

(cl-defstruct wingman-job
  command agent (status 'running) (output "") call entry
  waiters)                              ; Calls of emacs_shell_look.

(defvar-local wingman-shell--stage nil
  "The command waiting at the prompt: a plist :command :call :timer :overlay.")
(defvar-local wingman-shell--job nil "The current or last `wingman-job'.")
(defvar-local wingman-shell--partial "" "An incomplete marker at the end of the output.")
(defvar-local wingman-shell--name nil "What the agent calls this shell.")
(defvar-local wingman-shell--ready nil "Non-nil once the first prompt was seen.")
(defvar-local wingman-shell--inserting nil)

(defvar-keymap wingman-shell-mode-map
  :parent shell-mode-map
  "C-c C-k" #'wingman-reject)

(define-derived-mode wingman-shell-mode shell-mode "Wingman-Shell"
  "A shell which an agent also types in."
  (setq-local comint-input-sender #'wingman-shell--send)
  (shell-dirtrack-mode -1)
  (add-hook 'comint-preoutput-filter-functions #'wingman-shell--filter nil t)
  (add-hook 'after-change-functions #'wingman-shell--after-change nil t))

(defconst wingman-shell--rc
  "[ -f ~/.bashrc ] && . ~/.bashrc
__wingman_prompt() { printf '\\033]133;D;%s;%s\\a' \"$?\" \"$PWD\"; }
PROMPT_COMMAND=__wingman_prompt
PS1='\\w $ ' PS2='> '
export PAGER=cat GIT_PAGER=cat
unset HISTFILE
"
  "Startup file of the shell.")

(defun wingman-shell-buffers (&optional root)
  "Return the shared shells, only those of ROOT if given."
  (cl-remove-if-not (lambda (b)
                      (let ((its (buffer-local-value 'wingman-shell--root b)))
                        (and its (or (null root) (equal its root)))))
                    (buffer-list)))

(defun wingman-shell-find (root name)
  "Return the shell NAME of ROOT, or nil."
  (cl-find name (wingman-shell-buffers root) :test #'equal
           :key (lambda (b) (buffer-local-value 'wingman-shell--name b))))

(defun wingman-shell-running ()
  "Return the commands now running in all shells."
  (cl-loop for b in (wingman-shell-buffers)
           when (with-current-buffer b (wingman-shell--busy-p))
           collect (wingman-job-command (buffer-local-value 'wingman-shell--job b))))

(defun wingman-shell-buffer (root &optional name)
  "Return the shell NAME, default \"main\", of ROOT, starting it if needed."
  (let* ((name (or name "main"))
         (buffer (or (wingman-shell-find root name)
                     (generate-new-buffer
                      (format "*wingman-shell %s%s*"
                              (file-name-nondirectory (directory-file-name root))
                              (if (equal name "main") "" (concat ":" name)))))))
    (unless (comint-check-proc buffer)
      (with-current-buffer buffer
        (setq default-directory root)
        (wingman-shell--start buffer)
        (setq wingman-shell--root root wingman-shell--name name
              wingman-shell--stage nil wingman-shell--job nil wingman-shell--ready nil)))
    buffer))

(defun wingman-shell--start (buffer)
  "Start bash in BUFFER, which is current."
  (with-file-modes #o700 (make-directory wingman-directory t))
  (let ((rc (expand-file-name "bashrc" wingman-directory))
        (process-environment (cons "TERM=dumb" process-environment)))
    (write-region wingman-shell--rc nil rc nil 'quiet)
    ;; Like `shell', start the process before the mode: hooks expect it.
    (make-comint-in-buffer "wingman-shell" buffer "bash" nil
                           "--noprofile" "--noediting" "--rcfile" rc "-i")
    (wingman-shell-mode)
    (let ((process (get-buffer-process buffer)))
      (set-process-query-on-exit-flag process nil)
      (add-function :before (process-sentinel process)
                    (lambda (process _)
                      (when (and (not (process-live-p process))
                                 (buffer-live-p (process-buffer process)))
                        (with-current-buffer (process-buffer process)
                          (wingman-shell--finish-job "shell exited"))))))))

(defun wingman-shell (&optional new)
  "Switch to a shell shared with the agent, asking which if there are several.
With prefix NEW, name one to be created."
  (interactive "P")
  (let* ((project (project-current t))
         (root (expand-file-name (project-root project)))
         (names (mapcar (lambda (b) (buffer-local-value 'wingman-shell--name b))
                        (wingman-shell-buffers root))))
    (pop-to-buffer
     (wingman-shell-buffer root (cond (new (read-string "New shell: "))
                                      ((cdr names) (completing-read "Shell: " names nil t))
                                      (t (car names)))))))

(defun wingman-shell--show (buffer)
  "Show the end of the shell in the agent's window."
  (when-let* ((window (wingman-show buffer)))
    (set-window-point window (with-current-buffer buffer (point-max)))))

;;;; Input

(defun wingman-shell--pmark ()
  (process-mark (get-buffer-process (current-buffer))))

(defun wingman-shell--busy-p ()
  (and wingman-shell--job (eq (wingman-job-status wingman-shell--job) 'running)))

(wingman-deftool "emacs_shell_enter" write
    ((command string "The command")
     (shell string "Name of the shell, default \"main\".  A new name opens another shell" :optional)
     (background boolean "Return as soon as it has started" :optional)
     (wait integer "Seconds to wait for it to finish, default 20, at most 45" :optional))
    "Type a command into a shell shared with the user, and return its output and exit code.  The user may edit the command before it runs; the result says what really ran.  Shells keep their directory and run independently: give servers, watchers and long builds a shell of their own, with `background', and go on working.  This replaces any background shells of your own.  The end of a background command is reported with a later result, or wait for it with emacs_shell_look.  The command `exit' closes a shell.  Only for running programs: project files are read with emacs_read_buffer, not cat, sed, head or tail, which are refused; searched with emacs_search; and changed with emacs_edit_buffer."
    (call)
  (let* ((command (string-trim (wingman-arg call 'command)))
         (root (wingman-call-root call))
         (old (wingman-shell-find root (wingman-arg call 'shell "main"))))
    (wingman-describe call command)
    (when (string-match-p wingman-shell-refuse-regexp command)
      (error "Refused: change files with emacs_edit_buffer, where the user can see it"))
    (when-let* ((file (wingman-shell--file-read
                       command (if old (buffer-local-value 'default-directory old) root) root)))
      (error "Refused, nothing was run: read %s with emacs_read_buffer, where the user can see it.  Run the rest of the command, if any, without it" file))
    (let ((buffer (wingman-shell-buffer root (wingman-arg call 'shell))))
      (wingman-shell--show buffer)
      (wingman-shell--when-ready call buffer command 50))))

(defun wingman-shell--file-read (command directory root)
  "Return a file of ROOT which COMMAND, run in DIRECTORY, merely prints.
Files outside ROOT do not count, as emacs_read_buffer refuses them.
Like `wingman-shell-refuse-regexp', this only catches habits."
  (let ((start 0) found)
    ;; Each match is one simple command; separators may occur in quotes.
    (while (and (not found)
                (string-match "\\(?:'[^']*'\\|\"\\(?:[^\"\\]\\|\\\\.\\)*\"\\|\\\\.\\|[^;&|\n'\"\\]\\)+"
                              command start))
      (setq start (match-end 0))
      ;; `split-string-shell-command' stumbles over quoted semicolons.
      (let ((words (mapcar (lambda (word) (replace-regexp-in-string "['\"\\]" "" word))
                           (let ((text (match-string 0 command)) (from 0) all)
                             (while (string-match "\\(?:'[^']*'\\|\"\\(?:[^\"\\]\\|\\\\.\\)*\"\\|\\\\.\\|[^ \t'\"\\]\\)+"
                                                  text from)
                               (setq from (match-end 0))
                               (push (match-string 0 text) all))
                             (nreverse all)))))
        (while (member (car words) '("rtk" "proxy" "command")) (pop words))
        (when (and (member (car words) wingman-shell-readers)
                   ;; Following a log is no reading.
                   (not (cl-some (lambda (w) (string-match-p "\\`-\\(?:[fF]\\|-follow\\)" w)) words)))
          (setq found
                (cl-loop for word in (cdr words)
                         for file = (expand-file-name word directory)
                         when (and (not (string-prefix-p "-" word))
                                   (cl-some (lambda (f) (and (file-regular-p f)
                                                             (wingman--file-allowed-p f root)))
                                            (or (ignore-errors (file-expand-wildcards file))
                                                (list file))))
                         return word)))))
    found))

(defun wingman-shell--when-ready (call buffer command tries)
  "Stage COMMAND once the shell has printed its first prompt."
  (with-current-buffer buffer
    (cond (wingman-shell--ready (wingman-shell--put call command))
          ((= tries 0) (error "The shell did not start"))
          (t (wingman-later call 0.1 #'wingman-shell--when-ready
                            call buffer command (1- tries))))))

(defun wingman-shell--comment (call)
  "Return the reason for CALL, to be displayed after its command."
  (propertize (concat "  # " (wingman--short (wingman-call-reason call))) 'face 'shadow))

(defun wingman-shell--put (call command)
  "Put COMMAND at the prompt of the current buffer."
  (cond
   (wingman-shell--stage (error "Another command still waits for the user at the prompt"))
   ((wingman-shell--busy-p)
    (error "Still running: %s.  Use another shell, emacs_shell_look or emacs_shell_interrupt"
           (wingman-job-command wingman-shell--job)))
   ((/= (wingman-shell--pmark) (point-max))
    (error "The user is typing in the shell; try again later")))
  (let ((overlay nil) (beg (point-max))
        (at-end (= (point) (point-max))))
    (save-excursion
      (goto-char beg)
      (let ((wingman-shell--inserting t)) (insert command)))
    (when at-end (goto-char (point-max)))
    (dolist (window (get-buffer-window-list nil nil 'visible))
      (when (= (window-point window) beg) (set-window-point window (point-max))))
    (setq overlay (make-overlay beg (point-max)))
    (overlay-put overlay 'face 'wingman-shell-staged)
    (overlay-put overlay 'after-string (wingman-shell--comment call))
    (setq wingman-shell--stage (list :command command :call call :overlay overlay))
    (let ((buffer (current-buffer)))
      (setf (wingman-call-cancel call) (lambda () (wingman-shell--unstage buffer)))
      (if (or (eq wingman-pacing 'step)
              (string-match-p wingman-shell-confirm-regexp command))
          (wingman-shell--ask)
        (setq wingman-shell--stage
              (plist-put wingman-shell--stage :timer
                         (wingman-later call (if (eq wingman-pacing 'fast) 0 (wingman-delay wingman-shell-delay))
                                        #'wingman-shell--submit buffer)))))))

(defun wingman-shell--ask ()
  "Leave the staged command to the user."
  (let ((call (plist-get wingman-shell--stage :call)) (buffer (current-buffer)))
    (when-let* ((timer (plist-get wingman-shell--stage :timer))) (cancel-timer timer))
    (setf (wingman-call-approve call) (lambda () (wingman-shell--submit buffer)))
    (wingman-wait call "Not executed: the user has not approved this command yet, and it was withdrawn.  Ask them.")
    (overlay-put (plist-get wingman-shell--stage :overlay) 'after-string
                 (propertize "  # waiting for you: RET runs it, C-c C-k rejects it" 'face 'warning))))

(defun wingman-shell--after-change (beg &rest _)
  "Do not send the staged command by itself once the user touches it."
  (when (and wingman-shell--stage (not wingman-shell--inserting)
             (>= beg (wingman-shell--pmark))
             (not (wingman-call-approve (plist-get wingman-shell--stage :call))))
    (wingman-shell--ask)))

(defun wingman-shell--unstage (buffer)
  "Remove the staged command from BUFFER, it will not run."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when wingman-shell--stage
        (when-let* ((timer (plist-get wingman-shell--stage :timer))) (cancel-timer timer))
        (delete-overlay (plist-get wingman-shell--stage :overlay))
        (setq wingman-shell--stage nil)
        (when (get-buffer-process buffer)
          (delete-region (wingman-shell--pmark) (point-max)))))))

(defun wingman-shell--submit (buffer)
  "Send what stands at the prompt of BUFFER."
  (with-current-buffer buffer
    (when wingman-shell--stage
      (let ((windows (get-buffer-window-list nil nil 'visible)))
        (goto-char (point-max))
        (comint-send-input)
        (dolist (window windows) (set-window-point window (point-max)))))))

(defun wingman-shell--send (process input)
  "Send INPUT to PROCESS and keep track of whose command it is."
  (let* ((stage wingman-shell--stage) (call (plist-get stage :call))
         (blank (string-blank-p input)))
    (cond
     ((wingman-shell--busy-p)           ; Input for a running program.
      (comint-simple-send process input))
     ((and stage blank)
      (wingman-fail call "Not executed: the user deleted the command.")
      (comint-simple-send process ""))
     (blank (comint-simple-send process ""))
     (t
      (when stage
        (setq wingman-shell--stage nil)
        ;; Keep the reason next to the command, as a comment.
        (let ((overlay (plist-get stage :overlay)))
          (move-overlay overlay comint-last-input-start
                        (max comint-last-input-start (1- comint-last-input-end)))
          (overlay-put overlay 'face nil)
          (overlay-put overlay 'evaporate t)
          (overlay-put overlay 'after-string (wingman-shell--comment call)))
        (when-let* ((timer (plist-get stage :timer))) (cancel-timer timer))
        (setf (wingman-call-cancel call) nil
              (wingman-call-approve call) nil)
        (wingman--stop-waiting call)
        (wingman-release call))
      (let ((entry (if stage (wingman-call-entry call)
                     (car (push (make-wingman-entry :time (current-time) :name "user_shell"
                                                    :reason "(you)")
                                wingman--timeline)))))
        (setf (wingman-entry-summary entry) input
              (wingman-entry-marker entry) (copy-marker (wingman-shell--pmark)))
        (setq wingman-shell--job
              (make-wingman-job :command input :agent (and stage t) :call call :entry entry)))
      (if (string-match-p "\n" input)
          ;; Line by line, the shell would prompt after every command.
          (let ((file (make-temp-file (expand-file-name "command-" wingman-directory) nil ".sh"
                                      (concat input "\n"))))
            (comint-simple-send process (format ". %s; (exit $?)" (shell-quote-argument file)))
            (run-at-time 5 nil (lambda () (ignore-errors (delete-file file)))))
        (comint-simple-send process input))
      (when stage
        (let ((edited (not (equal (string-trim input) (plist-get stage :command)))))
          (when edited
            (wingman-event wingman-shell--root "changed your command to: %s" input))
          (run-at-time (if (wingman-arg call 'background) 1
                         (max 1 (min 45 (wingman-arg call 'wait 20))))
                       nil
                       #'wingman-shell--reply (current-buffer) call wingman-shell--job)))))))

;;;; Output

(defun wingman-shell--filter (string)
  "Take the prompt markers out of STRING, and collect the output of the job."
  (let ((text (concat wingman-shell--partial string)) (visible "") (start 0))
    (setq wingman-shell--partial "")
    (while (string-match "\e\\]133;D;\\([0-9]+\\);\\([^\a]*\\)\a" text start)
      (let ((before (substring text start (match-beginning 0)))
            (status (string-to-number (match-string 1 text)))
            (directory (match-string 2 text)))
        (setq start (match-end 0)
              visible (concat visible before)
              wingman-shell--ready t)
        (when (file-directory-p directory)
          (setq default-directory (file-name-as-directory directory)))
        (wingman-shell--collect before)
        (wingman-shell--finish-job status)))
    (setq text (substring text start))
    (when-let* ((cut (string-match "\e\\(?:\\][^\a]*\\)?\\'" text)))
      (setq wingman-shell--partial (substring text cut)
            text (substring text 0 cut)))
    (wingman-shell--collect text)
    (concat visible text)))

(defun wingman-shell--collect (text)
  (when (wingman-shell--busy-p)
    (let ((all (concat (wingman-job-output wingman-shell--job) text)))
      ;; Bounded, yet cheap: only trim when far over the limit.
      (when (> (length all) (* 8 wingman-shell-max-output))
        (setq all (substring all (- (* 4 wingman-shell-max-output)))))
      (setf (wingman-job-output wingman-shell--job) all))))

(defun wingman-shell--clean (output)
  "Return the end of OUTPUT as plain text."
  (let* ((text (ansi-color-filter-apply (string-replace "\r\n" "\n" output)))
         (text (string-trim-right (replace-regexp-in-string "^[^\n]*\r" "" text)))
         (extra (- (length text) wingman-shell-max-output)))
    (if (> extra 0)
        (format "[%d earlier characters omitted]\n%s" extra (substring text extra))
      text)))

(defun wingman-shell--finish-job (status)
  "Record that the running job ended with STATUS."
  (when (wingman-shell--busy-p)
    (let* ((job wingman-shell--job) (call (wingman-job-call job))
           (entry (wingman-job-entry job)))
      (setf (wingman-job-status job) status
            (wingman-entry-status entry) (if (integerp status) (format "exit %d" status) status)
            (wingman-entry-output entry) (wingman-shell--clean (wingman-job-output job)))
      (cond ((wingman-job-waiters job)
             (dolist (waiter (wingman-job-waiters job))
               (wingman-shell--reply (current-buffer) waiter job)))
            ((and call (not (wingman-call-done call)))
             (wingman-shell--reply (current-buffer) call job))
            (call (wingman-notice wingman-shell--root "your command in shell %s finished, %s: %s" wingman-shell--name
                                  (wingman-entry-status entry) (wingman-job-command job)))
            (t (wingman--log entry)
               (wingman-event wingman-shell--root "ran `%s' in shell %s, %s, output ends with:\n%s"
                              (wingman-job-command job) wingman-shell--name
                              (wingman-entry-status entry)
                              (let ((out (wingman-entry-output entry)))
                                (substring out (max 0 (- (length out) 1500))))))))))

(defun wingman-shell--describe-job (job directory)
  (let ((status (wingman-job-status job)))
    (format "%s$ %s\n[%s, now in %s]\n%s"
            (if (wingman-job-agent job) "" "(run by the user) ")
            (wingman-job-command job)
            (pcase status
              ('running "still running")
              ((pred integerp) (format "exit %d" status))
              (_ status))
            (abbreviate-file-name directory)
            (wingman-shell--clean (wingman-job-output job)))))

(defun wingman-shell--reply (buffer call job)
  "Answer CALL with the present state of JOB."
  (unless (or (wingman-call-done call) (not (buffer-live-p buffer)))
    (wingman-done call (wingman-shell--describe-job
                        job (buffer-local-value 'default-directory buffer)))))

(defun wingman-shell--existing (call)
  "Return the shell CALL names, which must exist."
  (let ((name (wingman-arg call 'shell "main")))
    (or (wingman-shell-find (wingman-call-root call) name)
        (error "There is no shell %s; there are: %s" name
               (or (mapconcat (lambda (b) (buffer-local-value 'wingman-shell--name b))
                              (wingman-shell-buffers (wingman-call-root call)) ", ")
                   "")))))

(defun wingman-shell--summary (root except)
  "List the shells of ROOT other than EXCEPT."
  (mapconcat (lambda (b)
               (with-current-buffer b
                 (format "\n[other shell] %s: %s" wingman-shell--name
                         (if wingman-shell--job
                             (format "%s (%s)" (wingman-job-command wingman-shell--job)
                                     (wingman-entry-status (wingman-job-entry wingman-shell--job)))
                           "idle"))))
             (remq except (wingman-shell-buffers root)) ""))

(wingman-deftool "emacs_shell_look" control
    ((shell string "Name of the shell, default \"main\"" :optional)
     (wait integer "Seconds to wait for a running command to finish, default 0, at most 45" :optional))
    "Return the last or running command of a shared shell, with its output and exit code, and list the other shells."
    (call)
  (let ((buffer (wingman-shell--existing call)) (wait (min 45 (wingman-arg call 'wait 0))))
    (with-current-buffer buffer
      (let ((job wingman-shell--job)
            (others (wingman-shell--summary (wingman-call-root call) buffer)))
        (cond
         ((and (> wait 0) (wingman-shell--busy-p))
          (push call (wingman-job-waiters job))
          (setf (wingman-call-cancel call)
                (lambda () (setf (wingman-job-waiters job) (remq call (wingman-job-waiters job)))))
          (run-at-time wait nil #'wingman-shell--reply buffer call job))
         (t
          (wingman-done
           call (concat (if job (wingman-shell--describe-job job default-directory) "Nothing has run yet.")
                        (when wingman-shell--stage
                          (format "\nWaiting for the user at the prompt: %s"
                                  (plist-get wingman-shell--stage :command)))
                        others))))))))

(wingman-deftool "emacs_shell_interrupt" control
    ((shell string "Name of the shell, default \"main\"" :optional))
    "Send C-c to the command you are running in a shared shell."
    (call)
  (with-current-buffer (wingman-shell--existing call)
    (cond ((not (wingman-shell--busy-p)) (error "Nothing is running"))
          ((not (wingman-job-agent wingman-shell--job))
           (error "That command is the user's own; leave it to them")))
    (interrupt-process (get-buffer-process (current-buffer)) comint-ptyp)
    (wingman-done call "Interrupted.  Look again to see how it ended.")))

(provide 'wingman-shell)
;;; wingman-shell.el ends here
