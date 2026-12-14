;;; lifestream-tests.el --- Tests for Lifestream  -*- lexical-binding: t; -*-

;;; Commentary:

;; emacs -Q --batch -L . -l lifestream-tests.el -f ert-run-tests-batch-and-exit
;;
;; The Denote test is skipped unless Denote is in `load-path'.

;;; Code:

(require 'ert)
(require 'lifestream)
(require 'lifestream-agent-shell)
(require 'lifestream-denote)
(require 'lifestream-elfeed)
(require 'lifestream-eww)
(require 'lifestream-git)
(require 'lifestream-org)
(require 'lifestream-gnus)
(require 'lifestream-org-agenda)
(require 'lifestream-terminal)

(defvar denote-directory)
(defvar project--list)
(defvar project-list-file)

(defmacro lifestream-tests--with-env (&rest body)
  "Run BODY with a fresh database and home directory `dir'."
  (declare (indent 0) (debug t))
  `(let* ((dir (file-name-as-directory (make-temp-file "lifestream" t)))
          ;; Files in `dir' itself must not count as temporary.
          (temporary-file-directory
           (let ((tmp (expand-file-name "tmp/" dir))) (make-directory tmp) tmp))
          (lifestream-database-file (expand-file-name "db/x.sqlite" dir))
          (lifestream--db nil)
          (lifestream--queue nil)
          (lifestream--last-seen (make-hash-table :test #'equal))
          (lifestream-paused nil)
          (lifestream-providers nil)
          (lifestream--started-providers nil)
          (lifestream--providers (copy-sequence lifestream--providers))
          (make-backup-files nil)
          ;; Do not add test projects to the user's list.
          (project-list-file (expand-file-name "projects" dir))
          (project--list 'unset))
     (unwind-protect (save-window-excursion ,@body)
       (lifestream-mode -1)
       (dolist (name lifestream--included-providers)
         (funcall (lifestream--provider-mode name) -1))
       (when (get-buffer "*lifestream*") (kill-buffer "*lifestream*"))
       (dolist (buffer (buffer-list))
         (when (string-prefix-p dir (or (buffer-file-name buffer) ""))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-directory dir t))))

(defun lifestream-tests--save (file &optional text)
  "Append TEXT to FILE and save it in a visiting buffer."
  (with-current-buffer (find-file-noselect file)
    (goto-char (point-max))
    (insert (or text "x"))
    (save-buffer)))

(defun lifestream-tests--docs (&optional as-of)
  "Return all documents as of AS-OF."
  (lifestream--flush)
  (lifestream--select (or as-of (float-time)) 100 t))

(ert-deftest lifestream-saves-are-grouped ()
  (lifestream-tests--with-env
    (lifestream-mode 1)
    (let ((file (expand-file-name "笔记.txt" dir)))
      (dotimes (_ 3) (lifestream-tests--save file))
      (pcase-let ((`((,_ ,key ,kind ,path ,title ,_ ,saves))
                   (lifestream-tests--docs)))
        (should (equal (list key kind path title saves)
                       (list file "file" file "笔记.txt" 3))))
      (should (= #o600 (file-modes lifestream-database-file))))))

(ert-deftest lifestream-mode-off-stops-recording-and-flushes ()
  (lifestream-tests--with-env
    (lifestream-mode 1)
    (lifestream-tests--save (expand-file-name "a" dir))
    (lifestream-mode -1)
    (should-not lifestream--queue)
    (should-not (memq 'lifestream--on-save (default-value 'after-save-hook)))
    (lifestream-tests--save (expand-file-name "b" dir))
    (should (= 1 (length (lifestream-tests--docs))))))

(ert-deftest lifestream-exclusions-and-pause ()
  (lifestream-tests--with-env
    (lifestream-mode 1)
    (should (lifestream--excluded-p "/ssh:host:/a"))
    (should (lifestream--excluded-p "/home/x/.authinfo"))
    (should (lifestream--excluded-p "/home/x/a.org.gpg"))
    (let ((lifestream-exclude (list (lambda (f) (string-suffix-p "no" f)))))
      (lifestream-tests--save (expand-file-name "no" dir)))
    (let ((lifestream-paused t))
      (lifestream-tests--save (expand-file-name "a" dir)))
    (should-not (lifestream-tests--docs))))

(ert-deftest lifestream-visits ()
  (lifestream-tests--with-env
    (let ((a (expand-file-name "a" dir)) (b (expand-file-name "b" dir)))
      (lifestream-mode 1)
      (write-region "" nil a) (write-region "" nil b)
      ;; Opened, but never shown.
      (lifestream--finish-visit (find-file-noselect b))
      (should-not lifestream--queue)
      (switch-to-buffer (find-file-noselect a))
      (let ((lifestream-record-visits nil))
        (lifestream--finish-visit (current-buffer)))
      (let ((lifestream-record-visits (lambda (f) (equal f b))))
        (lifestream--finish-visit (current-buffer)))
      (should-not lifestream--queue)
      ;; Repeated visits count once.
      (lifestream--finish-visit (current-buffer))
      (lifestream--finish-visit (current-buffer))
      (should (equal (mapcar #'cdr lifestream--queue) `(("visit" ,a))))
      ;; The timer is started by window changes.
      (lifestream--on-window-change)
      (should (timerp lifestream--visit-timer))
      (lifestream--cancel-visit)
      (lifestream--flush)
      (should-not (lifestream--select (float-time) 10 nil)))))

(ert-deftest lifestream-mode-times-selected-buffer ()
  (lifestream-tests--with-env
    (switch-to-buffer (find-file-noselect (expand-file-name "a" dir)))
    (lifestream-mode 1)
    (should (eq lifestream--visit-buffer (current-buffer)))))

(ert-deftest lifestream-as-of-and-bad-events ()
  (lifestream-tests--with-env
    (setq lifestream--queue (list (list 300.0 "save" "/a")
                                  (list 250.0 "save" 'bad)
                                  (list 200.0 "save" "/b")
                                  (list 100.0 "save" "/a")))
    (let ((inhibit-message t))
      (should (equal (mapcar #'cadr (lifestream-tests--docs)) '("/a" "/b"))))
    (should (equal (mapcar #'cadr (lifestream-tests--docs 200.0)) '("/b" "/a")))
    (should-not lifestream--queue)))

(ert-deftest lifestream-locked-database-keeps-queue ()
  (lifestream-tests--with-env
    (lifestream--db)
    (sqlite-pragma lifestream--db "busy_timeout = 1")
    (let ((other (sqlite-open lifestream-database-file)))
      (sqlite-execute other "BEGIN IMMEDIATE")
      (setq lifestream--queue (list (list 1.0 "save" "/a")))
      (should-error (lifestream--flush))
      (should (= 1 (length lifestream--queue)))
      (sqlite-execute other "ROLLBACK")
      (sqlite-close other)
      (should (= 1 (length (lifestream-tests--docs)))))))

(ert-deftest lifestream-viewer ()
  (lifestream-tests--with-env
    (lifestream-mode 1)
    (let ((a (expand-file-name "a" dir)) (b (expand-file-name "b" dir))
          (lifestream-page-size 1))
      (lifestream-tests--save a)
      (lifestream-tests--save b)
      (lifestream)
      (should (string-match-p "Today" (buffer-string)))
      (should (equal b (lifestream--file-at-point)))
      (should-not (string-match-p " a " (buffer-string)))
      (lifestream-more)
      (should (string-match-p " a " (buffer-string)))
      (should (equal b (lifestream--file-at-point)))
      (cl-letf (((symbol-function 'y-or-n-p) #'always)) (lifestream-forget))
      (should (equal (mapcar #'cadr (lifestream-tests--docs)) (list a)))
      (should (file-exists-p b))
      (lifestream-goto-date (encode-time 0 0 12 1 1 2000))
      (should (string-match-p "Nothing" (buffer-string)))
      (lifestream-goto-now)
      (should (equal a (lifestream--file-at-point)))
      (delete-file a)
      (should-error (lifestream-open) :type 'user-error))))

(ert-deftest lifestream-denote-keeps-history-across-renames ()
  (skip-unless (require 'denote nil t))
  (lifestream-tests--with-env
    (let* ((denote-directory dir)
           (old (expand-file-name "20260101T120000--old__x.org" dir))
           (new (expand-file-name "20260101T120000--new__x.org" dir)))
      (lifestream-mode 1)
      ;; Recorded as a plain file before the integration is enabled.
      (lifestream-tests--save old "#+title: A 标题\n")
      (should (equal "file" (nth 2 (car (lifestream-tests--docs)))))
      (lifestream-denote-mode 1)
      (lifestream-tests--save old)
      (should (equal '("denote:20260101T120000" "note")
                     (take 2 (cdar (lifestream-tests--docs)))))
      (should (equal "A 标题" (nth 4 (car (lifestream-tests--docs)))))
      (rename-file old new)
      (lifestream)
      (should (equal new (lifestream--file-at-point)))
      (lifestream-tests--save new)
      (let ((docs (lifestream-tests--docs)))
        (should (= 1 (length docs)))
        (should (equal new (nth 3 (car docs))))
        (should (= 3 (nth 6 (car docs))))))))

(ert-deftest lifestream-terminal-agent-program ()
  (cl-flet ((program (comm args) (lifestream-terminal--agent
                                  `((comm . ,comm) (args . ,args)))))
    (should (equal "claude" (program "claude" "claude --resume")))
    (should (equal "codex" (program "MainThread" "node /usr/bin/codex -x")))
    (should-not (program "vim" "vim claude"))
    (should-not (program "bash" "-bash"))))

(ert-deftest lifestream-terminal-documents ()
  (lifestream-tests--with-env
    (lifestream-mode 1)
    (lifestream-terminal-mode 1)
    (let* ((default-directory dir)
           (process-environment
            (cons (concat "CLAUDE_CONFIG_DIR=" dir) process-environment))
           (lifestream-terminal-agents '("claude" "sleep"))
           (agent (expand-file-name "claude" dir))
           (process-connection-type t)
           (buffer (generate-new-buffer "term")))
      (unwind-protect
          (with-current-buffer buffer
            (setq default-directory dir major-mode 'ghostel-mode)
            ;; A plain shell.
            (let ((last-command-event ?\r)) (run-hooks 'pre-command-hook))
            (let ((last-command-event ?x)) (run-hooks 'pre-command-hook))
            (should (equal (mapcar (lambda (e) (plist-get (nth 2 e) :key))
                                   lifestream--queue)
                           (list (concat "terminal:shell:" dir))))
            ;; An agent running in it.
            (make-symbolic-link (executable-find "sleep") agent)
            (let* ((process (start-process "agent" buffer agent "30"))
                   (pid (process-id process)))
              (set-process-query-on-exit-flag process nil)
              (with-timeout (5 (ert-fail "Agent did not start"))
                (while (not (string-match-p
                             "claude" (or (alist-get 'args (process-attributes pid))
                                          "")))
                  (sleep-for 0.05)))
              (should (equal (concat "claude:" dir)
                             (plist-get (lifestream-terminal--describe) :id)))
              (make-directory (expand-file-name "sessions" dir))
              (write-region (format "{\"pid\":%d,\"sessionId\":\"abc\",\"name\":\"Secret\"}"
                                    pid)
                            nil (expand-file-name (format "sessions/%d.json" pid)
                                                  dir))
              (let ((subject (lifestream-terminal--describe)))
                (should (equal "claude:abc" (plist-get subject :id)))
                (should-not (string-search "Secret" (plist-get subject :title))))
              (let ((lifestream-agent-titles t))
                (should (equal "claude · Secret"
                               (plist-get (lifestream-terminal--describe) :title))))
              (should (eq buffer (lifestream-terminal--open "claude:abc" dir)))
              ;; Sessions in one directory stay separate.
              (lifestream-record 'terminal "input" (lifestream-terminal--describe))
              (should (= 2 (length (lifestream-tests--docs))))))
        (kill-buffer buffer))
      (let ((lifestream-terminal-function (lambda () 'new)) kill-ring
            (inhibit-message t) interprogram-cut-function)
        (should (eq 'new (lifestream-terminal--open "claude:abc" dir)))
        (should (equal "claude --resume abc" (car kill-ring)))))))

(defvar lifestream-tests--hook nil)

(ert-deftest lifestream-defprovider ()
  (lifestream-tests--with-env
    (lifestream-mode 1)
    (let* ((default-directory dir) opened
           (define (lambda (title)
                     (eval `(lifestream-defprovider test
                              "Test."
                              :glyph "T"
                              :events '((lifestream-tests--hook
                                         "poke" (lambda (id)
                                                  (when (equal id "bad")
                                                    (error "Bad"))
                                                  (and id (list :id id
                                                                :title ,title)))))
                              :open ,(lambda (id file)
                                       (setq opened (list id file)) t))
                           t)))
           (poke (lambda (id)
                   (run-hook-with-args 'lifestream-tests--hook id)))
           (inhibit-message t))
      (unwind-protect
          (progn
            (funcall define "One")
            (funcall poke "a")
            (should-not lifestream--queue)
            (funcall 'lifestream-test-mode 1)
            (funcall poke nil)
            (funcall poke "bad")
            (funcall poke "a:b")
            ;; Redefining an enabled provider keeps it on, once.
            (funcall define "Two")
            (should (= 1 (length lifestream-tests--hook)))
            (funcall poke "a:b")
            (pcase-let ((`((,_ . ,fields)) (lifestream-tests--docs)))
              (should (equal (list (nth 0 fields) (nth 1 fields) (nth 2 fields)
                                   (nth 3 fields) (nth 5 fields))
                             (list "test:a:b" "test" dir "Two" 2))))
            (lifestream)
            (should (string-match-p " T Two" (buffer-string)))
            (lifestream-open)
            (should (equal opened (list "a:b" dir)))
            (funcall 'lifestream-test-mode -1)
            (should-not lifestream-tests--hook)
            ;; Its documents stay visible.
            (should (= 1 (length (lifestream-tests--docs)))))
        (setq lifestream-tests--hook nil)
        (set 'lifestream-test-mode nil)))))

(ert-deftest lifestream-gnus-names ()
  (should (equal "Ann" (lifestream-gnus--name "Ann <a@x.org>, Bob <b@x.org>")))
  (should (equal "山田 太郎" (lifestream-gnus--name "山田 太郎 <t@x.org>")))
  (should (equal "Doe, J" (lifestream-gnus--name "\"Doe, J\" <j@x.org>")))
  (should (equal "a@x.org" (lifestream-gnus--name "<a@x.org>, b@x.org")))
  (should (equal "a@x.org" (lifestream-gnus--name "a@x.org")))
  (should (equal "?" (lifestream-gnus--name nil))))

(ert-deftest lifestream-gnus-read-send-open ()
  (lifestream-tests--with-env
    (require 'gnus)
    (require 'message)
    (lifestream-mode 1)
    (lifestream-gnus-mode 1)
    (with-temp-buffer
      (insert "From: me@x.org\nTo: Ann <ann@x.org>\nSubject: Hi\n"
              "Message-ID: <1@x>\n" mail-header-separator "\nBody\n")
      (run-hooks 'message-sent-hook))
    (pcase-let ((`((,_ ,key ,kind ,file ,title . ,_)) (lifestream-tests--docs)))
      (should (equal (list key kind file title)
                     '("gnus:<1@x>" "mail" "(sent)" "Hi → Ann"))))
    (lifestream)
    (should-error (lifestream-open) :type 'user-error)
    (let ((lifestream-exclude '("\\`nnml:private")))
      (should (lifestream--excluded-p "nnml:private")))))

(defvar org-agenda-files)
(defvar org-persist-directory)

(defun lifestream-tests--stamp (days &optional suffix)
  "Return an Org timestamp DAYS from now, ending in SUFFIX."
  (format-time-string (concat "<%Y-%m-%d %a" suffix ">")
                      (+ (lifestream--day-start days) (* 12 3600))))

(ert-deftest lifestream-mode-starts-providers ()
  (lifestream-tests--with-env
    (let ((lifestream-providers '(gnus terminal)))
      (lifestream-gnus-mode 1)
      (lifestream-mode 1)
      (should (and lifestream-gnus-mode lifestream-terminal-mode))
      (should-not lifestream-denote-mode)
      (lifestream-mode 1)
      (should lifestream-terminal-mode)
      (lifestream-mode -1)
      (should-not lifestream-terminal-mode)
      ;; This one was turned on separately.
      (should lifestream-gnus-mode))
    (let ((lifestream-providers t))
      (lifestream-mode 1)
      (should (cl-every #'lifestream--provider-enabled-p
                        (mapcar #'lifestream--provider
                                lifestream--included-providers))))
    ;; A missing provider does not prevent the others.
    (lifestream-mode -1)
    (let ((lifestream-providers '(no-such terminal)) warned)
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (&rest _) (setq warned t))))
        (lifestream-mode 1))
      (should (and warned lifestream-mode lifestream-terminal-mode)))))

(ert-deftest lifestream-project ()
  (lifestream-tests--with-env
    (lifestream-mode 1)
    (let* ((a (file-name-as-directory (expand-file-name "a_" dir)))
           (other (file-name-as-directory (expand-file-name "a_b" dir)))
           (project-find-functions
            (list (lambda (d) (and (string-prefix-p a d) (cons 'transient a))))))
      (make-directory (expand-file-name "sub" a) t)
      (make-directory other)
      (lifestream-tests--save (expand-file-name "sub/in" a))
      (lifestream-tests--save (expand-file-name "out" other))
      ;; What belongs to the project as a whole has its root as the file.
      (push (list (float-time) "input"
                  (list :key "test:1" :kind "agent" :file a :title "agent"))
            lifestream--queue)
      (lifestream)
      (goto-char (point-min))
      (search-forward " in ")
      (lifestream-project)
      (should (equal (buffer-name) "*lifestream: a_*"))
      (unwind-protect
          (progn
            (should (string-search " in " (buffer-string)))
            (should (string-search "agent" (buffer-string)))
            (should-not (string-search " out " (buffer-string)))
            (should (string-search "a_/" (lifestream--header-line))))
        (kill-buffer))
      (lifestream)
      (should (string-search " out " (buffer-string))))))

(ert-deftest lifestream-org-agenda ()
  (lifestream-tests--with-env
    (let* ((org-persist-directory (expand-file-name "persist" dir))
           (file (expand-file-name "a.org" dir))
           (org-agenda-files (list file))
           (stamp #'lifestream-tests--stamp))
      (with-temp-file file
        (insert "* TODO [#A] Draft [[https://x.org][paper]] :tag:\nSCHEDULED: "
                (funcall stamp 3 " 10:00-11:30")
                "\n* TODO Submit\nDEADLINE: " (funcall stamp 4 " -9d")
                "\n* Weekly\n** Meeting\nSCHEDULED: " (funcall stamp -2 " 09:00 +1w")
                "\n* Trip\n" (funcall stamp 1) "--" (funcall stamp 2)
                "\n* DONE Finished\nSCHEDULED: " (funcall stamp 2)
                "\n* TODO Overdue\nSCHEDULED: " (funcall stamp -5)
                "\n* TODO Today\nSCHEDULED: " (funcall stamp 0)
                "\n* Earlier\n" (funcall stamp 0 " 00:00")
                "\n* TODO Missed\nSCHEDULED: " (funcall stamp 0 " 00:00")
                "\n* DONE Old\nDEADLINE: " (funcall stamp -3)
                "\n* TODO Late\nDEADLINE: " (funcall stamp -1)
                "\n* Far\n" (funcall stamp 30) "\n"))
      (lifestream-mode 1)
      (lifestream)
      (should-not (string-search "Draft" (buffer-string)))
      (lifestream-org-agenda-mode 1)
      (revert-buffer)
      (should (equal (mapcar (lambda (doc)
                               (list (round (- (time-to-days (nth 5 doc))
                                               (time-to-days nil)))
                                     (and (not (nth 7 doc))
                                          (format-time-string "%H:%M" (nth 5 doc)))
                                     (nth 2 doc) (nth 4 doc)))
                             (lifestream--future))
                     '((12 "09:00" "scheduled" "Meeting")
                       (5 "09:00" "scheduled" "Meeting")
                       (4 nil "deadline" "Submit")
                       (3 "10:00" "scheduled" "Draft paper")
                       (2 nil "event" "Trip")
                       (1 nil "event" "Trip")
                       (0 nil "scheduled" "Today")
                       ;; Overdue.
                       (0 "00:00" "scheduled" "Missed")
                       (-1 nil "deadline" "Late")
                       (-2 nil "scheduled" "Meeting")
                       (-5 nil "scheduled" "Overdue"))))
      (should (string-match-p "Overdue\n +00:00 .*Missed.*\n +-1d .*Late"
                              (buffer-string)))
      ;; Nothing is stored, not even for opening the files.
      (should-not (lifestream-tests--docs))
      (should-not (bound-and-true-p org-agenda-markers))
      ;; Opening goes to the entry, and building an agenda does not break it.
      (goto-char (point-min))
      (search-forward "Draft")
      (should-error (lifestream-forget) :type 'user-error)
      (org-agenda-reset-markers)
      (lifestream-open)
      (should (equal file buffer-file-name))
      (should (looking-at "\\* TODO \\[#A\\] Draft"))
      ;; A later date extends the future; a past one hides it.
      (lifestream)
      (lifestream-goto-date (time-add nil (* 30 86400)))
      (should (string-search "Far" (buffer-string)))
      (lifestream-goto-date (time-add nil (* -1 86400)))
      (should-not (string-search "Trip" (buffer-string)))
      (lifestream-goto-now)
      (should (string-search "Trip" (buffer-string)))
      (lifestream-toggle-future)
      (should-not (string-search "Trip" (buffer-string))))))

(defun lifestream-tests--git (dir &rest args)
  "Call Git with ARGS in DIR."
  (let ((default-directory dir))
    (unless (eql 0 (apply #'call-process "git" nil nil nil args))
      (error "Git failed: %S" args))))

(ert-deftest lifestream-git ()
  (skip-unless (executable-find "git"))
  (lifestream-tests--with-env
    (let* ((process-environment
            (append (list "GIT_CONFIG_GLOBAL=/dev/null" "GIT_CONFIG_SYSTEM=/dev/null"
                          "GIT_DIR")
                    process-environment))
           (repo (file-name-as-directory (expand-file-name "repo" dir)))
           (now (truncate (float-time)))
           (commit (lambda (subject age email)
                     (let ((process-environment
                            (cons (format "GIT_COMMITTER_DATE=@%d +0000" (- now age))
                                  process-environment)))
                       (lifestream-tests--git
                        repo "commit" "--allow-empty" "-m" subject
                        (format "--author=A <%s>" email)))))
           (titles (lambda (as-of limit)
                     (let ((lifestream--as-of as-of) (lifestream--limit limit)
                           (lifestream--visits t))
                       (mapcar (lambda (doc) (nth 4 doc)) (lifestream--past))))))
      (make-directory repo)
      (lifestream-tests--git repo "init" "-q")
      (lifestream-tests--git repo "config" "user.email" "me@x.org")
      (lifestream-tests--git repo "config" "user.name" "Me")
      (lifestream-mode 1)
      (lifestream-git-mode 1)
      ;; A repository without commits is no problem.
      (lifestream-tests--save (expand-file-name "f" repo))
      (lifestream--flush)
      (should (equal (funcall titles nil 9) '("f")))
      (funcall commit "Ancient" (* 400 86400) "me@x.org")
      (funcall commit "First 提交" 3000 "me@x.org")
      (funcall commit "Not mine" 2500 "you@x.org")
      (funcall commit "Second" 2000 "me@x.org")
      (should (equal (funcall titles nil 9) '("f" "Second" "First 提交")))
      (should (equal (funcall titles (- now 2100.0) 9) '("First 提交")))
      ;; One more than the limit says that there is more.
      (should (equal (funcall titles nil 1) '("f" "Second")))
      (let ((lifestream-git-author nil))
        (should (member "Not mine" (funcall titles nil 9))))
      (let ((lifestream--directory repo))
        (should (member "Second" (funcall titles nil 9))))
      (let ((lifestream--directory (expand-file-name "other/" dir)))
        (should-not (funcall titles nil 9)))
      (lifestream)
      (goto-char (point-min))
      (search-forward "◆ Second")
      (unless (require 'magit nil t)
        (lifestream-open)
        (should (string-search "Second" (buffer-string)))))))

(ert-deftest lifestream-org-activity ()
  (require 'org-capture)
  (require 'org-clock)
  (lifestream-tests--with-env
    (let* ((org-persist-directory (expand-file-name "persist" dir))
           (file (expand-file-name "a.org" dir))
           (org-capture-templates
            `(("t" "T" entry (file ,file) "* Caught" :immediate-finish t)))
           (org-clock-persist nil)
           (inhibit-message t)
           (last (lambda ()
                   (lifestream--flush)
                   (take 3 (cddr (cl-find "file" (lifestream-tests--docs)
                                          :key #'caddr :test-not #'equal))))))
      (write-region "* P\n** TODO Task [[https://x.org][one]]\n** TODO Other\n:PROPERTIES:\n:ID: abc\n:END:\n"
                    nil file)
      (lifestream-mode 1)
      (lifestream-org-mode 1)
      (with-current-buffer (find-file-noselect file)
        (goto-char (point-min))
        (search-forward "Task")
        (org-todo "TODO")
        (should-not (funcall last))
        (org-clock-in)
        (should (equal (funcall last) (list "clocked" file "Task one")))
        (org-clock-out)
        (org-todo "DONE")
        (should (equal (funcall last) (list "done" file "Task one")))
        (should (= 3 (nth 6 (car (lifestream-tests--docs)))))
        (search-forward "Other")
        (org-todo "DONE")
        (should (equal "org:(id \"abc\")" (nth 1 (car (lifestream-tests--docs)))))
        (org-capture nil "t")
        (should (equal (funcall last) (list "captured" file "Caught")))
        (save-buffer))
      (lifestream)
      (goto-char (point-min))
      (search-forward "Task one")
      (lifestream-open)
      (should (looking-at "\\*\\* DONE Task")))))

(defvar eww-data)

(ert-deftest lifestream-eww ()
  (lifestream-tests--with-env
    (lifestream-mode 1)
    (lifestream-eww-mode 1)
    (let ((lifestream-visit-delay 0.01)
          (buffer (generate-new-buffer "eww")))
      (unwind-protect
          (progn
            (switch-to-buffer buffer)
            (setq major-mode 'eww-mode)
            (setq-local eww-data '(:url "https://x.org/a?b=1#c" :title " Page\n"))
            (run-hooks 'eww-after-render-hook)
            (sleep-for 0.05)
            (should (equal (take 4 (cdar (lifestream-tests--docs)))
                           '("eww:https://x.org/a?b=1" "web" "x.org" "Page")))
            (setq-local eww-data '(:url "file:///etc/passwd" :title "x"))
            (should-not (lifestream-eww--describe)))
        (kill-buffer buffer)))))

(defvar elfeed-db-directory)
(defvar elfeed-show-entry-switch)
(declare-function elfeed-entry--create "elfeed-db")
(declare-function elfeed-db-add "elfeed-db")
(declare-function elfeed-db-get-feed "elfeed-db")
(declare-function elfeed-feed-title "elfeed-db")

(ert-deftest lifestream-elfeed ()
  (skip-unless (and (require 'elfeed nil t) (require 'elfeed-show nil t)))
  (lifestream-tests--with-env
    (let* ((elfeed-db-directory (expand-file-name "elfeed" dir))
           (lifestream-visit-delay 0.01)
           (feed "https://x.org/feed") (id '("x.org" . "1")))
      (lifestream-mode 1)
      (lifestream-elfeed-mode 1)
      (eval `(setf (elfeed-feed-title ,(elfeed-db-get-feed feed)) "Blog"
                   (elfeed-feed-url ,(elfeed-db-get-feed feed)) ,feed)
            t)
      (elfeed-db-add (list (elfeed-entry--create
                            :id id :title "Entry" :link "https://x.org/1"
                            :date (float-time) :feed-id feed)))
      (lifestream-elfeed--open (prin1-to-string id) nil)
      (sleep-for 0.05)
      (should (equal (take 4 (cdar (lifestream-tests--docs)))
                     (list "elfeed:(\"x.org\" . \"1\")" "feed"
                           "Blog" "Entry")))
      (should-error (lifestream-elfeed--open "(\"x\" . \"y\")" nil)
                    :type 'user-error))))

(ert-deftest lifestream-filter-parsing ()
  (should (equal (mapcar #'butlast
                         (lifestream--filter-terms
                          "a -kind:x \"two words\" in:\"My Dir\" https://x -\"b c\" kind: \"op"))
                 '((nil nil "a") (t "kind" "x") (nil nil "two words")
                   (nil "in" "My Dir") (nil nil "https://x") (t nil "b c")
                   (nil nil "kind:") (nil nil "op"))))
  (should (equal "2026-12-01 2026-12-31"
                 (let ((range (lifestream--parse-date "2026-12")))
                   (concat (format-time-string "%F " (car range))
                           (format-time-string "%F" (cdr range))))))
  (should (= (car (lifestream--parse-date "1w")) (lifestream--day-start -7)))
  (should-error (lifestream--parse-date "2026-1") :type 'user-error))

(ert-deftest lifestream-filtering ()
  (lifestream-tests--with-env
    (let* ((home (expand-file-name "~/org/"))
           (add (lambda (days action kind file title)
                  (push (list (+ 1 (lifestream--day-start days)) action
                              (list :key (concat "t:" title) :kind kind
                                    :file file :title title))
                        lifestream--queue)))
           (titles (lambda (filter)
                     (lifestream-filter filter)
                     (mapcar (lambda (doc) (nth 4 doc)) (lifestream--past)))))
      (funcall add -40 "save" "file" home "Old Paper")
      (funcall add -9 "save" "note" home "Twice")
      (funcall add -3 "visit" "mail" "INBOX" "Re: paper draft")
      (funcall add -1 "save" "note" home "论文 paper")
      (funcall add -1 "save" "note" home "Twice")
      (lifestream)
      (should (equal (funcall titles "PAPER")
                     '("论文 paper" "Re: paper draft" "Old Paper")))
      (should (equal (funcall titles "paper -draft since:7d") '("论文 paper")))
      (should (equal (funcall titles "论文") '("论文 paper")))
      (should (equal (funcall titles "kind:mail,file") '("Re: paper draft" "Old Paper")))
      (should (equal (funcall titles "in:~/org -kind:note") '("Old Paper")))
      (should (equal (funcall titles "in:inbox") '("Re: paper draft")))
      ;; A document with later activity is still found in the past.
      (should (equal (funcall titles "until:5d") '("Twice" "Old Paper")))
      (should (equal (funcall titles "on:9d") '("Twice")))
      (should (equal (funcall titles "on:3d") '("Re: paper draft")))
      (should-error (lifestream-filter "since:nonsense") :type 'user-error)
      (should (equal lifestream--filter "on:3d"))
      (should-not (funcall titles "nothing"))
      (should (string-search "Nothing matches" (buffer-string)))
      ;; Widening removes one term.
      (lifestream-filter "paper in:\"org\" kind:note")
      (lifestream-widen)
      (should (equal lifestream--filter "paper in:\"org\""))
      (lifestream-widen)
      (lifestream-widen)
      (should-error (lifestream-widen) :type 'user-error)
      ;; The limit counts matches.
      (let ((lifestream-page-size 1))
        (lifestream-filter "paper")
        (should (string-search "论文" (buffer-string)))
        (should-not (string-search "Old" (buffer-string)))
        (should (string-search "older documents" (buffer-string)))
        (lifestream-more)
        (lifestream-more)
        (should (string-search "Old" (buffer-string)))))))

(ert-deftest lifestream-filter-live ()
  (lifestream-tests--with-env
    (dolist (title '("alpha" "beta"))
      (push (list 1.0 "save" (concat "/" title)) lifestream--queue))
    (lifestream)
    (let (seen)
      (cl-letf (((symbol-function 'run-with-idle-timer)
                 (lambda (_s _r function) (funcall function) nil))
                ((symbol-function 'read-from-minibuffer)
                 (lambda (&rest _)
                   (let ((stream (current-buffer)))
                     (with-temp-buffer
                       (run-hooks 'minibuffer-setup-hook)
                       (dolist (text '("al" " since:20"))
                         (insert text)
                         (push (with-current-buffer stream (buffer-string)) seen))
                       (signal 'quit nil))))))
        (should (eq 'quit (condition-case nil (lifestream--read-filter)
                            (quit 'quit)))))
      (should (= 2 (length seen)))
      (should-not (string-search "beta" (cadr seen)))
      ;; An incomplete date changes nothing, and quitting restores.
      (should (equal (car seen) (cadr seen)))
      (should (equal "" lifestream--filter))
      (should (string-search "beta" (buffer-string))))))

(defvar bookmark-alist)
(defvar bookmark-default-file)
(defvar bookmark-save-flag)

(ert-deftest lifestream-saved-streams ()
  (require 'bookmark)
  (lifestream-tests--with-env
    (let ((bookmark-alist nil) (bookmark-save-flag nil) (inhibit-message t)
          (bookmark-default-file (expand-file-name "bookmarks" dir)))
      (dolist (title '("alpha" "beta"))
        (push (list 1.0 "save" (concat "/" title)) lifestream--queue))
      (lifestream)
      (lifestream-filter "alpha")
      (lifestream-save-stream "A")
      (lifestream)
      (should (string-search "beta" (buffer-string)))
      (unwind-protect
          (progn
            (lifestream-stream "A")
            (should (equal (buffer-name) "*lifestream: A*"))
            (should (equal lifestream--filter "alpha"))
            (should-not (string-search "beta" (buffer-string)))
            (bury-buffer)
            (bookmark-jump "A")
            (should (equal (buffer-name) "*lifestream: A*")))
        (kill-buffer "*lifestream: A*")))))

(provide 'lifestream-tests)
;;; lifestream-tests.el ends here
