;;; lifestream-tests.el --- Tests for Lifestream  -*- lexical-binding: t; -*-

;;; Commentary:

;; emacs -Q --batch -L . -l lifestream-tests.el -f ert-run-tests-batch-and-exit
;;
;; The Denote test is skipped unless Denote is in `load-path'.

;;; Code:

(require 'ert)
(require 'lifestream)
(require 'lifestream-view)
(require 'lifestream-agent-shell)
(require 'lifestream-denote)
(require 'lifestream-elfeed)
(require 'lifestream-eww)
(require 'lifestream-bangumi)
(require 'lifestream-git)
(require 'lifestream-org)
(require 'lifestream-summary)
(require 'lifestream-gnus)
(require 'lifestream-mu4e)
(require 'lifestream-notmuch)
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
          ;; Do not find the user's agent sessions.
          (process-environment
           (append (mapcar (lambda (variable) (concat variable "=" dir "none"))
                           '("CLAUDE_CONFIG_DIR" "CODEX_HOME" "PI_CODING_AGENT_DIR"))
                   process-environment))
          ;; Antigravity has no such variable.
          (lifestream-agent-logs
           (mapcar (lambda (agent)
                     (if (equal (car agent) "agy")
                         `("agy" :home ,(concat dir "agy") ,@(cdr agent))
                       agent))
                   (progn (require 'lifestream-agent-logs)
                          lifestream-agent-logs)))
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
      (should (equal b (lifestream--current-file
                                 (lifestream--document-at-point))))
      (should-not (string-match-p " a " (buffer-string)))
      (lifestream-more)
      (should (string-match-p " a " (buffer-string)))
      (should (equal b (lifestream--current-file
                                 (lifestream--document-at-point))))
      (cl-letf (((symbol-function 'y-or-n-p) #'always)) (lifestream-forget))
      (should (equal (mapcar #'cadr (lifestream-tests--docs)) (list a)))
      (should (file-exists-p b))
      (lifestream-goto-date (encode-time 0 0 12 1 1 2000))
      (should (string-match-p "Nothing" (buffer-string)))
      (lifestream-goto-now)
      (should (equal a (lifestream--current-file
                                 (lifestream--document-at-point))))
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
      (should (equal new (lifestream--current-file
                                 (lifestream--document-at-point))))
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
              (write-region (format "{\"pid\":%d,\"sessionId\":\"abc\"}"
                                    pid)
                            nil (expand-file-name (format "sessions/%d.json" pid)
                                                  dir))
              (make-directory (expand-file-name "projects/x" dir) t)
              (write-region "{\"aiTitle\":\"Secret\"}" nil
                            (expand-file-name "projects/x/abc.jsonl" dir))
              (let ((subject (lifestream-terminal--describe)))
                (should (equal "claude:abc" (plist-get subject :id)))
                (should (equal "claude · Secret" (plist-get subject :title))))
              (let* ((lifestream-agent-titles nil)
                     (subject (lifestream-terminal--describe)))
                (should-not (string-search "Secret" (plist-get subject :title))))
              (should (eq buffer (lifestream-terminal--open "claude:abc" dir)))
              ;; Sessions in one directory stay separate.
              (lifestream-record 'terminal "input" (lifestream-terminal--describe))
              (should (= 2 (length (lifestream-tests--docs))))))
        (kill-buffer buffer))
      (let* ((new (generate-new-buffer "new"))
             (lifestream-terminal-function (lambda () new))
             (inhibit-message t))
        (unwind-protect
            (progn
              (with-current-buffer new (setq major-mode 'shell-mode))
              (should (eq new (lifestream-terminal--open "claude:abc" dir)))
              (should (equal "claude --resume abc"
                             (with-current-buffer new (buffer-string)))))
          (kill-buffer new))))))

(defun lifestream-tests--log (file lines age)
  "Write LINES to the agent log FILE, last written AGE seconds ago."
  (make-directory (file-name-directory file) t)
  (let ((coding-system-for-write 'utf-8-unix))
    (write-region (mapconcat #'json-serialize lines "\n") nil file))
  (set-file-times file (- (float-time) age)))

(ert-deftest lifestream-agent-sessions ()
  (lifestream-tests--with-env
    (let* ((process-environment
            (append (list (concat "CLAUDE_CONFIG_DIR=" dir "claude")
                          (concat "CODEX_HOME=" dir "codex")
                          (concat "PI_CODING_AGENT_DIR=" dir "pi"))
                    process-environment))
           (work (expand-file-name "论文" dir))
           (id (lambda (n) (format "%08d-0000-0000-0000-000000000000" n)))
           (time (lambda (age) (format-time-string "%FT%T.000Z" (- (float-time) age) t)))
           (shown (lambda () (mapcar (lambda (doc) (list (lifestream-doc-key doc) (lifestream-doc-count doc)))
                                     (lifestream--past))))
           (lifestream--visits t) (lifestream--limit 20))
      (make-directory work)
      (lifestream-tests--log
       (format "%sclaude/projects/x/%s.jsonl" dir (funcall id 1))
       `((:type "mode") (:type "user" :cwd ,work :timestamp ,(funcall time 9000))
         (:type "ai-title" :aiTitle "Old") (:type "ai-title" :aiTitle "标题"))
       100)
      ;; This belongs to the session, and is not one.
      (lifestream-tests--log
       (format "%sclaude/projects/x/%s/subagents/agent-a.jsonl" dir (funcall id 1))
       `((:cwd ,work :timestamp ,(funcall time 50))) 50)
      (cl-loop for (n source) in '((2 "cli") (3 (:subagent "review")))
               do (lifestream-tests--log
                   (format "%scodex/sessions/2026/12/01/rollout-2026-12-01T00-00-00-%s.jsonl"
                           dir (funcall id n))
                   `((:timestamp ,(funcall time 8000) :type "session_meta"
                      :payload (:cwd ,work :source ,source)))
                   200))
      (lifestream-tests--log
       (format "%spi/sessions/--x--/2026-12-01T00-00-00-000Z_%s.jsonl" dir
               (funcall id 4))
       `((:type "session" :timestamp ,(funcall time 400) :cwd "/gone/away")) 300)
      (lifestream-mode 1)
      (lifestream-terminal-mode 1)
      (let ((claude (concat "terminal:claude:" (funcall id 1)))
            (codex (concat "terminal:codex:" (funcall id 2)))
            (pi (concat "terminal:pi:" (funcall id 4))))
        (should (equal (funcall shown) `((,claude 1) (,codex 1) (,pi 1))))
        (let ((titles (lambda () (mapcar (lambda (doc) (lifestream-doc-title doc))
                                         (lifestream--past)))))
          (should (equal (funcall titles)
                         '("claude · 标题" "codex · 论文 · 00000002"
                           "pi · away · 00000004")))
          (let ((lifestream-agent-titles nil))
            (should (equal "claude · 论文 · 00000001" (car (funcall titles)))))
          ;; A name is better than a title, and the last name counts.
          (lifestream-tests--log
           (format "%sclaude/projects/x/%s.jsonl" dir (funcall id 1))
           `((:cwd ,work :timestamp ,(funcall time 9000))
             (:type "agent-name" :agentName "Mine \"1\"")
             (:type "ai-title" :aiTitle "标题"))
           99)
          (lifestream-tests--log
           (concat dir "codex/session_index.jsonl")
           `((:id ,(funcall id 2) :thread_name "Old")
             (:id ,(funcall id 2) :thread_name "新"))
           10)
          (lifestream-tests--log
           (format "%spi/sessions/--x--/2026-12-01T00-00-00-000Z_%s.jsonl" dir
                   (funcall id 4))
           `((:type "session" :timestamp ,(funcall time 400) :cwd "/gone/away")
             (:type "session_info" :id "a" :name "Pi name")
             (:type "message" :name "bash"))
           299)
          (should (equal (funcall titles)
                         '("claude · Mine \"1\"" "codex · 新" "pi · Pi name"))))
        (should (equal "/gone/away/" (nth 3 (nth 2 (lifestream--past)))))
        ;; None of them is stored, but they can be summarized.
        (save-window-excursion
          (let ((kill-ring nil) (interprogram-cut-function nil) (inhibit-message t))
            (lifestream)
            (lifestream-summarize)
            (should (string-search "3 documents" (buffer-string)))
            (lifestream-summary-copy)
            (should (string-search "3 documents" (car kill-ring)))))
        ;; In the past, the others were not there yet.
        (let ((lifestream--as-of (- (float-time) 8500)))
          (should (equal (funcall shown) `((,claude 1)))))
        (let ((lifestream--directory (file-name-as-directory work)))
          (should (equal (funcall shown) `((,claude 1) (,codex 1)))))
        (let ((lifestream-exclude '("^/gone/")))
          (should (equal (funcall shown) `((,claude 1) (,codex 1)))))
        ;; Recorded events and logs are the same session.
        (let ((subject (let ((default-directory (file-name-as-directory work)))
                         (lifestream--subject
                          (lifestream--provider 'terminal)
                          (lifestream-terminal--agent-document
                           "codex" (funcall id 2) nil)))))
          (setq lifestream--queue
                (list (list (- (float-time) 250) "input" subject)
                      (list (- (float-time) 251) "input" subject)))
          (lifestream--flush)
          (should (equal (mapcar #'car (funcall shown)) (list claude codex pi)))
          (should (car (nth 1 (lifestream--past))))
          (setq lifestream--queue (list (list (- (float-time) 1) "input" subject)))
          (lifestream--flush)
          ;; Recorded without its name.
          (should (equal "codex · 新" (nth 4 (car (lifestream--past)))))
          (should (equal (mapcar #'car (funcall shown)) (list codex claude pi))))
        ;; Which one is running?
        (should (equal (funcall id 2) (lifestream-agent-logs-running
                                       "codex" work (- (float-time) 1000))))
        (should-not (lifestream-agent-logs-running "codex" work (float-time)))
        (should-not (lifestream-agent-logs-running "codex" dir 0))
        (should (equal "pi --session abc"
                       (lifestream-agent-logs-resume-command "pi" "abc")))))))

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

(ert-deftest lifestream-mail-names ()
  (should (equal "Ann" (lifestream-mail-name "Ann <a@x.org>, Bob <b@x.org>")))
  (should (equal "山田 太郎" (lifestream-mail-name "山田 太郎 <t@x.org>")))
  (should (equal "Doe, J" (lifestream-mail-name "\"Doe, J\" <j@x.org>")))
  (should (equal "a@x.org" (lifestream-mail-name "<a@x.org>, b@x.org")))
  (should (equal "a@x.org" (lifestream-mail-name "a@x.org")))
  (should (equal "?" (lifestream-mail-name nil))))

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
                               (list (round (- (time-to-days (lifestream-doc-time doc))
                                               (time-to-days nil)))
                                     (and (not (lifestream-doc-all-day doc))
                                          (format-time-string "%H:%M" (lifestream-doc-time doc)))
                                     (lifestream-doc-kind doc) (lifestream-doc-title doc)))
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
                       (mapcar (lambda (doc) (lifestream-doc-title doc)) (lifestream--past))))))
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
      ;; A commit that was replaced, but is still on another branch.
      (lifestream-tests--git repo "branch" "old")
      (let ((process-environment
             (cons (format "GIT_COMMITTER_DATE=@%d +0000" (- now 1999))
                   process-environment)))
        (lifestream-tests--git repo "commit" "--amend" "--allow-empty"
                               "-m" "Second"))
      (should (equal (funcall titles nil 9) '("f" "Second" "First 提交")))
      (let ((lifestream-git-all-branches t))
        (should (equal (funcall titles nil 9)
                       '("f" "Second" "Second" "First 提交"))))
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

(defvar bangumi--thread)
(defvar bangumi--comments-subject)
(defvar bangumi-web-server)

(ert-deftest lifestream-bangumi ()
  ;; Load it now, so that it does not replace the stub below.
  (skip-unless (require 'bangumi nil t))
  (lifestream-tests--with-env
    (lifestream-mode 1)
    (lifestream-bangumi-mode 1)
    (let ((lifestream-visit-delay 0.01)
          (bangumi-web-server "https://bgm.tv")
          (buffer (generate-new-buffer "bangumi"))
          opened)
      (unwind-protect
          (cl-letf (((symbol-function 'bangumi-open-url)
                     (lambda (url) (setq opened url))))
            (switch-to-buffer buffer)
            (setq major-mode 'bangumi-thread-mode)
            (setq-local bangumi--thread
                        '(:url "https://bgm.tv/subject/topic/1" :title "A topic"
                          :subtitle "A show"))
            (lifestream--on-window-change)
            (sleep-for 0.05)
            (should (equal (take 4 (cdar (lifestream-tests--docs)))
                           '("bangumi:https://bgm.tv/subject/topic/1" "bangumi"
                             "A show" "A topic")))
            (should (lifestream-bangumi--open "https://bgm.tv/subject/topic/1" "A show"))
            (should (equal opened "https://bgm.tv/subject/topic/1"))
            ;; Not before it is shown.
            (setq-local bangumi--thread '(:url "https://bgm.tv/ep/2"))
            (should-not (lifestream-bangumi--describe))
            (setq major-mode 'bangumi-comments-mode)
            (setq-local bangumi--comments-subject '(3 "Show"))
            (should (equal (lifestream-bangumi--describe)
                           '(:id "https://bgm.tv/subject/3/comments"
                             :title "Comments on Show" :file "Show"))))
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
                     (mapcar (lambda (doc) (lifestream-doc-title doc)) (lifestream--past)))))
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

(defun lifestream-tests--add (time action kind file title)
  "Queue an event for a made-up document."
  (push (list time action (list :key (concat "t:" title) :kind kind
                                :file file :title title))
        lifestream--queue))

(defun lifestream-tests--sort-queue ()
  "Put the queue in order, as recording would."
  (setq lifestream--queue (sort lifestream--queue
                                (lambda (a b) (> (car a) (car b))))))

(ert-deftest lifestream-around-and-history ()
  (lifestream-tests--with-env
    (let ((noon (+ (lifestream--day-start -3) 43200)))
      (lifestream-tests--add noon "visit" "mail" "INBOX" "Email")
      (lifestream-tests--add (- noon 1800) "save" "file" "/src/a" "near")
      (lifestream-tests--add (+ noon 5400) "save" "file" "/src/b" "far")
      (dolist (minutes '(0 1 2 100))
        (lifestream-tests--add (+ (lifestream--day-start -1) 36000 (* 60 minutes))
                               "save" "file" "/src/a" "near"))
      (lifestream-tests--sort-queue)
      (lifestream)
      (search-forward "Email")
      (lifestream-around (lifestream--time-at-point))
      (unwind-protect
          (progn
            ;; The document is shown as it was then, despite later events.
            (should (equal '("Email" "near")
                           (mapcar (lambda (doc) (lifestream-doc-title doc)) (lifestream--past))))
            (should (equal '(0 1) (mapcar (lambda (doc) (lifestream-doc-count doc))
                                          (lifestream--past))))
            (should (equal "Email" (nth 4 (lifestream--document-at-point))))
            (lifestream-around-more)
            (should (string-search "far" (buffer-string)))
            (lifestream-around-less)
            (lifestream-around-less)
            (should (string-search "near" (buffer-string)))
            (should-error (lifestream-save-stream "x") :type 'user-error))
        (kill-buffer))
      (lifestream)
      (should-error (lifestream-around-more) :type 'user-error)
      (goto-char (point-min))
      (search-forward "near")
      (lifestream-history)
      (unwind-protect
          (progn
            (should (string-search "5 events on 2 days" (buffer-string)))
            (should (string-match-p "10:00–10:02 +save ×3" (buffer-string)))
            (should (string-match-p "11:40 +save\n" (buffer-string)))
            (should (string-match-p "11:30 +save\n" (buffer-string)))
            (search-forward "11:30")
            (should (= (- noon 1800) (lifestream--time-at-point)))
            (lifestream-around (lifestream--time-at-point))
            (should (string-search "Email" (buffer-string)))
            (kill-buffer "*lifestream: around*"))
        (kill-buffer "*lifestream: history*")))))

(ert-deftest lifestream-summary ()
  (require 'ol)
  (lifestream-tests--with-env
    (let ((project-find-functions nil) (kill-ring nil)
          (interprogram-cut-function nil) (inhibit-message t)
          (at (lambda (days) (+ (lifestream--day-start days) 43200))))
      (make-directory (expand-file-name "p/" dir))
      (let ((a (expand-file-name "p/a" dir)))
        (lifestream-tests--add (funcall at -20) "save" "file" a "a")
        (lifestream-tests--add (funcall at -2) "save" "file" a "a")
        (lifestream-tests--add (funcall at -1) "save" "file" a "a")
        (dotimes (i 5)
          (lifestream-tests--add (+ i (funcall at -1)) "input" "agent" "/q/" "bot"))
        (push (list (funcall at -1) "visit" (expand-file-name "p/r [1]" dir))
              lifestream--queue)
        (lifestream-tests--add (funcall at -1) "done" "done" "/q/x.org" "Task")
        (lifestream-tests--sort-queue))
      (lifestream)
      (lifestream-filter "since:3d")
      (save-window-excursion
        (lifestream-summarize)
        (unwind-protect
            (let* ((sections (nth 2 lifestream-summary--data))
                   (rows (lambda (title)
                           (mapcar (lambda (row)
                                     (list (lifestream-summary-row-text row)
                                           (lifestream-summary-row-detail row)))
                                   (cdr (assoc title sections))))))
              ;; Only the events since then count.
              (should (string-search "4 documents · activity ×8 on 2 days"
                                     (nth 1 lifestream-summary--data)))
              ;; More days come before more activity.
              (should (equal (funcall rows "Projects")
                             '(("p" "2 documents · ×2 · 2 days")
                               ("q" "2 documents · ×6"))))
              (should (equal (mapcar #'cadr (funcall rows "Over time"))
                             '("4 documents · ×7" "1 document · ×1")))
              (should (equal (caar (funcall rows "Done")) "Task"))
              (should (equal (funcall rows "Most active")
                             '(("a" "×2 · 2 days") ("bot" "×5") ("Task" "×1"))))
              (should (equal (funcall rows "Only visited") '(("r [1]" nil))))
              (lifestream-summary-copy)
              (let ((text (current-kill 0)))
                (should (string-search "- Projects\n  - p (2 documents" text))
                (should (string-match-p "\\[\\[file:.*p/r .*\\]\\]" text)))
              ;; Lines lead to the stream behind them.
              (goto-char (point-min))
              (search-forward "agent")
              (lifestream-summary-open)
              (should (equal lifestream--filter "since:3d kind:agent"))
              (should (string-search "bot" (buffer-string)))
              (kill-buffer)
              (switch-to-buffer "*lifestream: summary*")
              (goto-char (point-min))
              (search-forward "█")
              (lifestream-summary-open)
              (should (equal lifestream--filter
                             (format-time-string "on:%F" (funcall at -1))))
              (kill-buffer))
          (kill-buffer "*lifestream: summary*")))
      ;; Longer times are divided into weeks or months.
      (lifestream-tests--add (funcall at -70) "save" "file" "/o" "old")
      (lifestream--flush)
      (lifestream)
      (save-window-excursion
        (lifestream-summarize)
        (let ((rows (cdr (assoc "Over time" (nth 2 lifestream-summary--data)))))
          (should (<= 3 (length rows) 5))
          (dolist (row rows)
            (should (string-match-p "\\`since:[-0-9]+ until:[-0-9]+\\'"
                                    (lifestream-summary-row-filter row)))))
        (kill-buffer))
      (lifestream-filter "nothing")
      (save-window-excursion
        (lifestream-summarize)
        (should (string-search "Nothing to summarize" (buffer-string)))
        (should-error (lifestream-summary-copy) :type 'user-error)
        (kill-buffer)))))

(ert-deftest lifestream-hooks-keep-their-defaults ()
  (let ((hook 'lifestream-tests--late-hook) (lifestream--pending-hooks nil)
        (after-load-functions nil))
    (unwind-protect
        (progn
          (lifestream--add-hook hook 'mine)
          (should-not (boundp hook))
          (lifestream--add-pending-hooks)
          (should after-load-functions)
          (eval `(defcustom ,hook '(theirs) "Test." :type 'hook :group 'lifestream)
                t)
          (lifestream--add-pending-hooks)
          (should (equal (symbol-value hook) '(mine theirs)))
          (should-not after-load-functions)
          (lifestream--remove-hook hook 'mine)
          (should (equal (symbol-value hook) '(theirs)))
          (makunbound hook)
          (lifestream--add-hook hook 'mine)
          (lifestream--remove-hook hook 'mine)
          (should-not lifestream--pending-hooks))
      (makunbound hook))))

(ert-deftest lifestream-mail-is-recorded-once ()
  (lifestream-tests--with-env
    (require 'message)
    (lifestream-mode 1)
    (let ((send (lambda (mode id)
                  (with-temp-buffer
                    (insert "To: Ann <a@x.org>\nSubject: Hi\nMessage-ID: <" id
                            ">\n" mail-header-separator "\n")
                    (setq major-mode mode)
                    (run-hooks 'message-sent-hook)
                    (mapcar (lambda (event) (plist-get (nth 2 event) :key))
                            (prog1 lifestream--queue
                              (setq lifestream--queue nil)))))))
      (dolist (name '(gnus mu4e notmuch))
        (funcall (lifestream--provider-mode name) 1))
      (should (equal (funcall send 'mu4e-compose-mode "1@x") '("mu4e:1@x")))
      (should (equal (funcall send 'notmuch-message-mode "1@x") '("notmuch:1@x")))
      (should (equal (funcall send 'message-mode "1@x") '("gnus:<1@x>")))
      ;; Gnus stands in.
      (lifestream-mu4e-mode -1)
      (should (equal (funcall send 'mu4e-compose-mode "1@x") '("gnus:<1@x>"))))))

(defvar recentf-list)
(defvar consult--buffer-display)

(ert-deftest lifestream-consult ()
  (require 'lifestream-consult)
  (lifestream-tests--with-env
    (lifestream-mode 1)
    (lifestream-eww-mode 1)
    (lifestream-git-mode 1)
    (let* ((a (expand-file-name "a.txt" dir))
           (b (expand-file-name "b.txt" dir))
           (recentf-list nil)
           (consult--buffer-display #'set-buffer))
      (lifestream-tests--save a)
      (lifestream-tests--save b)
      (kill-buffer (get-file-buffer b))
      (lifestream-record 'eww "visit" '(:id "http://x/1" :file "x" :title "Page"))
      (lifestream-record 'eww "visit" '(:id "http://x/2" :file "x" :title "Page"))
      (lifestream-record 'eww "visit" '(:id "http://x/3" :file "x" :title "Page"))
      (lifestream-record 'git "x" '(:id "123" :kind "commit" :title "Commit"))
      (lifestream-record 'git "x" '(:id "124" :kind "agent" :title "Agent"))
      (let ((items (cl-letf (((symbol-function 'lifestream-git--past)
                              (lambda (&rest _) (error "Should not be called"))))
                     (lifestream-consult--items))))
        ;; The open file, the commit and the agent are left out; names are
        ;; unique.
        (should (= 4 (length (delete-dups (copy-sequence items)))))
        (should (equal "✎ b.txt" (substring-no-properties (car (last items)))))
        (should (string-search "[web] x" (lifestream-consult--annotate (car items))))
        (with-temp-buffer
          (lifestream-consult--open (car (last items)))
          (should (equal b (buffer-file-name))))
        (kill-buffer (get-file-buffer b))
        (setq recentf-list (list b))
        (should (= 3 (length (lifestream-consult--items))))))))

(ert-deftest lifestream-snooze ()
  (lifestream-tests--with-env
    (let* ((file (expand-file-name "a.txt" dir))
           (now (float-time)) (inhibit-message t)
           (live (list (list :id "c1" :time (- now 50) :title "Commit" :file dir)))
           (provider (lifestream--provider 'git))
           (shown (lambda (f) (mapcar (lambda (doc) (lifestream-doc-title doc)) (funcall f))))
           (go (lambda (title)
                 (goto-char (point-min)) (search-forward title) (beginning-of-line))))
      (lifestream-mode 1)
      (lifestream-git-mode 1)
      (lifestream-tests--save file)
      (cl-letf (((lifestream-provider-past provider) (lambda (&rest _) live))
                ((symbol-function 'y-or-n-p) #'always))
        (lifestream)
        (funcall go "a.txt")
        (lifestream-snooze (+ now 3600))
        (should (equal (funcall shown #'lifestream--future) '("a.txt")))
        ;; It is still in the past as well, and point stays there.
        (should (equal (funcall shown #'lifestream--past) '("a.txt" "Commit")))
        (should-not (lifestream--reminder-p (lifestream--document-at-point)))
        (should-error (lifestream-snooze (- now 10)) :type 'user-error)
        ;; Moving it, also beyond what is shown.
        (lifestream-snooze (+ now 7200))
        (should (= 1 (length (lifestream--future))))
        (lifestream-snooze (+ now (* 90 86400)))
        (should-not (lifestream--future))
        (lifestream-snooze (+ now 7200))
        ;; What lifestream does not store can come back, too.
        (funcall go "Commit")
        (lifestream-snooze (+ now 1800))
        (should (equal (funcall shown #'lifestream--future) '("a.txt" "Commit")))
        (let ((lifestream--around (cons (- now 3600) (+ now 9000))))
          (should (equal (funcall shown #'lifestream--past) '("a.txt" "Commit"))))
        ;; Later.
        (cl-letf* ((later (+ now 1900))
                   ((symbol-function 'float-time)
                    (let ((old (symbol-function 'float-time)))
                      (lambda (&optional time) (if time (funcall old time) later)))))
          (should (equal (funcall shown #'lifestream--future) '("a.txt")))
          (should (equal (funcall shown #'lifestream--past)
                         '("Commit" "a.txt" "Commit")))
          (should (equal "git:c1" (nth 1 (car (lifestream--past))))))
        ;; Canceling keeps the history, if there is any.
        (dolist (title '("a.txt" "Commit"))
          (funcall go title)
          (should (lifestream--reminder-p (lifestream--document-at-point)))
          (lifestream-forget))
        (should-not (lifestream--future))
        (should (equal (funcall shown #'lifestream--past) '("a.txt" "Commit")))
        (should (equal '((1)) (sqlite-select (lifestream--db)
                                             "SELECT COUNT(*) FROM documents")))))))

(ert-deftest lifestream-snooze-prompt ()
  (require 'org)
  (let ((read (lambda (answer)
                (cl-letf (((symbol-function 'read-string) (lambda (&rest _) answer))
                          ((symbol-function 'read-from-minibuffer)
                           (lambda (&rest _) answer)))
                  (let ((org-read-date-popup-calendar nil))
                    (format-time-string "%F %H:%M" (car (lifestream--read-snooze-time)))))))
        (day (lambda (n) (format-time-string "%F" (+ 43200 (lifestream--day-start n))))))
    (should (equal (funcall read "") (concat (funcall day 1) " 09:00")))
    (should (equal (funcall read "+3d") (concat (funcall day 3) " 09:00")))
    (should (equal (funcall read "+2d 14:30") (concat (funcall day 2) " 14:30")))))

(ert-deftest lifestream-snooze-org ()
  (require 'org-agenda)
  (lifestream-tests--with-env
    (let* ((org-persist-directory (expand-file-name "persist" dir))
           (file (expand-file-name "a.org" dir))
           (org-agenda-files (list file))
           (stamp #'lifestream-tests--stamp)
           (inhibit-message t) (answer t) (asked 0)
           (at (lambda (n) (+ 32400 (lifestream--day-start n)))) ; 9:00
           (get (lambda (title property)
                  (with-current-buffer (find-file-noselect file)
                    (goto-char (point-min)) (re-search-forward (concat "^\\*.*" title))
                    (org-entry-get nil property))))
           (snooze (lambda (title &rest args)
                     (goto-char (point-min)) (search-forward title)
                     (apply #'lifestream-snooze args)))
           (reminders (lambda () (length (lifestream--reminders
                                          0 (+ (float-time) 1e7))))))
      (with-temp-file file
        (insert "* TODO Late\nSCHEDULED: " (funcall stamp -5)
                "\n* TODO Timed\nSCHEDULED: " (funcall stamp 3 " 10:00-11:30")
                "\n* TODO Weekly\nSCHEDULED: " (funcall stamp 6 " 09:00 +1w")
                "\n* TODO Report\nDEADLINE: " (funcall stamp -1)
                "\n* Trip\n" (funcall stamp 1)
                "\n* TODO Task\n* TODO Finish\n"))
      (lifestream-mode 1)
      (lifestream-org-mode 1)
      (lifestream-org-agenda-mode 1)
      (cl-letf (((symbol-function 'y-or-n-p)
                 (lambda (&rest _) (cl-incf asked) answer)))
        (lifestream)
        ;; Only a day.  Today is fine, even after 9:00.
        (funcall snooze "Late" (funcall at 2) t)
        (should (equal (funcall stamp 2) (funcall get "Late" "SCHEDULED")))
        (funcall snooze "Late" (lifestream--day-start 0) t)
        (should (equal (funcall stamp 0) (funcall get "Late" "SCHEDULED")))
        (should-error (funcall snooze "Late" (funcall at -1) t) :type 'user-error)
        (should-not (buffer-modified-p (get-file-buffer file)))
        ;; The time of day stays, or is replaced.
        (funcall snooze "Timed" (funcall at 4) t)
        (should (equal (funcall stamp 4 " 10:00-11:30")
                       (funcall get "Timed" "SCHEDULED")))
        (funcall snooze "Timed" (funcall at 5))
        (should (equal (funcall stamp 5 " 09:00") (funcall get "Timed" "SCHEDULED")))
        (should (= asked 0))
        ;; Repeating entries and deadlines need an answer.
        (funcall snooze "Weekly" (funcall at 7) t)
        (should (equal (funcall stamp 7 " 09:00 +1w")
                       (funcall get "Weekly" "SCHEDULED")))
        (setq answer nil)
        (should-error (funcall snooze "Weekly" (funcall at 8) t) :type 'user-error)
        (should (equal (funcall stamp 7 " 09:00 +1w")
                       (funcall get "Weekly" "SCHEDULED")))
        (funcall snooze "Report" (funcall at 2) t)
        (should (equal (funcall stamp 2) (funcall get "Report" "SCHEDULED")))
        (should (equal (funcall stamp -1) (funcall get "Report" "DEADLINE")))
        (setq answer t)
        (goto-char (point-min))
        (re-search-forward "-1d .*Report")
        (lifestream-snooze (funcall at 3) t)
        (should (equal (funcall stamp 3) (funcall get "Report" "DEADLINE")))
        (should-error (funcall snooze "Trip" (funcall at 3) t) :type 'user-error)
        ;; Entries that were recorded.
        (with-current-buffer (find-file-noselect file)
          (dolist (title '("Task" "Finish"))
            (goto-char (point-min)) (re-search-forward (concat "^\\*.*" title))
            (lifestream-record 'org "x" (lifestream-org--describe "captured")))
          (org-todo "DONE")
          (save-buffer))
        (revert-buffer)
        (funcall snooze "Task" (funcall at 2) t)
        (should (equal (funcall stamp 2) (funcall get "Task" "SCHEDULED")))
        (should (= 0 (funcall reminders)))
        (should (cl-find "Task" (lifestream--future) :key (lambda (d) (lifestream-doc-title d))
                         :test #'equal))
        ;; Done: do not touch the file.
        (funcall snooze "Finish" (funcall at 2) t)
        (should-not (funcall get "Finish" "SCHEDULED"))
        (should (= 1 (funcall reminders)))
        ;; The agenda would not show it, and there are other changes.
        (let ((org-agenda-files nil))
          (with-current-buffer (get-file-buffer file)
            (goto-char (point-max)) (insert "more\n"))
          (goto-char (point-max)) (search-backward "Task")
          (lifestream-snooze (funcall at 4) t)
          (should (equal (funcall stamp 4) (funcall get "Task" "SCHEDULED")))
          (should (= 2 (funcall reminders)))
          (should (buffer-modified-p (get-file-buffer file))))))))

(ert-deftest lifestream-agent-sessions-do-not-connect ()
  (lifestream-tests--with-env
    (let ((process-environment (cons (concat "PI_CODING_AGENT_DIR=" dir "pi")
                                     process-environment))
          (lifestream--limit 9))
      (cl-loop for cwd in '("/ssh:nowhere:/home/" "/gone/")
               for n from 1
               do (lifestream-tests--log
                   (format "%spi/sessions/x/%08d-0000-0000-0000-000000000000.jsonl"
                           dir n)
                   `((:cwd ,cwd :timestamp "2026-12-01T00:00:00Z")) 10))
      (lifestream-mode 1)
      (lifestream-terminal-mode 1)
      (cl-letf (((symbol-function 'tramp-file-name-handler)
                 (lambda (operation &rest args)
                   (if (eq operation 'file-remote-p) "/ssh:nowhere:"
                     (ert-fail (list operation args))))))
        (should (equal '("/gone/") (mapcar #'lifestream-doc-file
                                           (lifestream--past))))))))

(ert-deftest lifestream-search ()
  (require 'lifestream-search)
  (lifestream-tests--with-env
    (let* ((process-environment
            (append (list (concat "CLAUDE_CONFIG_DIR=" dir "claude")
                          (concat "CODEX_HOME=" dir "codex")
                          (concat "PI_CODING_AGENT_DIR=" dir "pi"))
                    process-environment))
           (id "00000000-0000-0000-0000-00000000000")
           (time "2026-12-01T00:00:00Z")
           (search (lambda (&rest args)
                     (apply #'lifestream-search args)
                     (with-timeout (5 (ert-fail "Search did not finish"))
                       (while lifestream-search--processes
                         (accept-process-output nil 0.01)))
                     (let (found)
                       (save-excursion
                         (goto-char (point-min))
                         (while (re-search-forward "✦ \\([a-z]+\\)" nil t)
                           (push (match-string 1) found)))
                       (nreverse found)))))
      (lifestream-tests--log
       (format "%sclaude/projects/x/%s1.jsonl" dir id)
       `((:type "user" :cwd "/w/one" :timestamp ,time
          :message (:role "user" :content "How do (parsers) \"work\"\nin Emacs?"))
         (:type "assistant" :message
          (:role "assistant" :content [(:type "thinking" :thinking "hidden")
                                       (:type "text" :text "用树解析器 C:\\x")]))
         (:type "user" :message
          (:role "user" :content [(:type "tool_result" :content "toolish")]))
         (:type "user" :isMeta t :message (:role "user" :content "metaish"))
         (:type "user" :message
          (:role "user" :content "<system-reminder>\ninjected</system-reminder>"))
         (:type "api-request-blob" :message (:role "user" :content "blobbish")))
       10)
      (lifestream-tests--log
       (format "%scodex/sessions/2026/12/01/rollout-x-%s2.jsonl" dir id)
       `((:type "session_meta" :timestamp ,time :payload (:cwd "/w/two"))
         (:type "response_item" :payload
          (:type "message" :role "user"
           :content [(:type "input_text" :text "# AGENTS.md instructions injected")
                     (:type "input_text" :text "emacs please")])))
       20)
      (lifestream-tests--log
       (format "%spi/sessions/x/x_%s3.jsonl" dir id)
       `((:type "session" :cwd "/w/one/sub" :timestamp ,time)
         (:type "message" :message
          (:role "assistant" :content [(:type "text" :text "EMACS it is")])))
       30)
      (lifestream-mode 1)
      (lifestream-terminal-mode 1)
      (dolist (program '("rg" "grep"))
        (when (executable-find program)
          (cl-letf* ((find (symbol-function 'executable-find))
                     ((symbol-function 'executable-find)
                      (lambda (name &rest _) (and (equal name program)
                                                  (funcall find name)))))
            (should (equal (funcall search "emacs") '("claude" "codex" "pi")))
            (should (equal (funcall search "emacs -in:two") '("claude" "pi")))
            (should-not (funcall search "emacs kind:file"))
            (should (equal (funcall search "emacs" "/w/one") '("claude" "pi")))
            ;; Case matters for words with capital letters only.
            (should (equal (funcall search "EMACS") '("pi")))
            (should (equal (funcall search "Emacs PARSERS") nil))
            (should (equal (funcall search "Emacs parsers") '("claude")))
            (should (equal (funcall search "EM acs") '("pi")))
            ;; All words, in any order, in one message.
            (should (equal (funcall search "emacs parsers") '("claude")))
            (should (equal (funcall search "emacs 解析") nil))
            (should (equal (funcall search "\"emacs please\"") '("codex")))
            (should (equal (funcall search "\"please emacs\"") nil))
            ;; Special characters.
            (should (equal (funcall search "(parsers)") '("claude")))
            (should (equal (funcall search "解析器") '("claude")))
            (should (equal (funcall search "C:\\x") '("claude")))
            (dolist (word '("hidden" "toolish" "metaish" "injected" "blobbish" ".*"))
              (should-not (funcall search word)))
            (should (string-search "Nothing found" (buffer-string))))))
      (should-error (lifestream-search " ") :type 'user-error)
      (should-error (lifestream-search "kind:agent") :type 'user-error)
      (should-error (lifestream-search "a since:x") :type 'user-error)
      (funcall search "emacs")
      (should (string-match-p "you +How do (parsers) \"work\" in Emacs\\?"
                              (buffer-string)))
      (should (string-search "pi:" (lifestream-doc-key
                                    (progn (lifestream-search-next 2)
                                           (lifestream--document-at-point)))))
      (should-error (lifestream-search-next 1) :type 'user-error)
      (lifestream-search-previous 2)
      (should (string-search "claude:" (lifestream-doc-key
                                        (lifestream--document-at-point))))
      (should-error (lifestream-search-previous 1) :type 'user-error)
      (should (equal "…cccc dddd eeee ffff gggg hhhh iiii word"
                     (substring-no-properties
                      (lifestream-search--snippet
                       "aaaa bbbb cccc dddd eeee ffff gggg hhhh iiii word" '("word")))))
      ;; Nothing is stored.
      (should-not (lifestream-tests--docs))
      (kill-buffer "*lifestream: search*"))))

(ert-deftest lifestream-search-files-and-commits ()
  (require 'lifestream-search)
  (lifestream-tests--with-env
    (let* ((repo (expand-file-name "repo/" dir))
           (a (expand-file-name "repo/a.txt" dir))
           (b (expand-file-name "b.txt" dir))
           (search (lambda (&rest args)
                     (apply #'lifestream-search args)
                     (with-timeout (5 (ert-fail "Search did not finish"))
                       (while lifestream-search--processes
                         (accept-process-output nil 0.01)))
                     (should-not lifestream-search--errors)
                     (sort (mapcar (lambda (found) (lifestream-doc-title (car found)))
                                   (hash-table-values lifestream-search--found))
                           #'string<))))
      (make-directory repo)
      (lifestream-tests--git repo "init" "-q")
      (lifestream-tests--git repo "config" "user.email" "me@x.org")
      (lifestream-tests--git repo "config" "user.name" "Me")
      (lifestream-tests--git repo "commit" "--allow-empty" "-m"
                             "Subject one\n\nThe body has a Zebra.\nAnd more.")
      (lifestream-tests--git repo "commit" "--allow-empty" "-m" "Other")
      (lifestream-mode 1)
      (lifestream-git-mode 1)
      (lifestream-eww-mode 1)
      (lifestream-tests--save a "first\nzebra here\nlast (x)\nstripes, zebra\n")
      (lifestream-tests--save b "stripes\n")
      (write-region "zebra" nil (expand-file-name "repo/unused.txt" dir))
      (lifestream-record 'eww "visit" '(:id "http://x" :file "x" :title "Zebras!"))
      (dolist (program '("rg" "grep"))
        (when (executable-find program)
          (cl-letf* ((find (symbol-function 'executable-find))
                     ((symbol-function 'executable-find)
                      (lambda (name &rest _)
                        (and (member name (list program "git"))
                             (funcall find name)))))
            (should (equal (funcall search "zebra") '("Subject one" "Zebras!" "a.txt")))
            (should (equal (funcall search "stripes") '("a.txt" "b.txt")))
            ;; Case matters for words with capital letters only.
            (should-not (funcall search "STRIPES"))
            (should (equal (funcall search "Zebra") '("Subject one" "Zebras!")))
            (should (equal (funcall search "Zebra SUBJECT") nil))
            (should (equal (funcall search "Zebra subject") '("Subject one")))
            (should-not (funcall search "Zebra first"))
            ;; Words can be in different lines of a file or message.
            (should (equal (funcall search "zebra first") '("a.txt")))
            (should (equal (funcall search "zebra subject") '("Subject one")))
            (should-not (funcall search "zebra nothing"))
            (should (equal (funcall search "(x)") '("a.txt")))
            (should-not (funcall search "z.bra"))
            ;; Filters, in the query and of the stream.
            (should (equal (funcall search "zebra kind:commit") '("Subject one")))
            (should (equal (funcall search "zebra" nil "-kind:commit,web") '("a.txt")))
            (should (equal (funcall search "stripes" repo) '("a.txt"))))))
      ;; The line with most words comes first, and opens there.
      (funcall search "zebra stripes")
      (goto-char (point-min))
      (should (re-search-forward "^ +4 +stripes, zebra\n +2 +zebra here" nil t))
      (beginning-of-line)
      (lifestream-search-open)
      (should (equal a buffer-file-name))
      (should (looking-at "zebra here"))
      ;; A file that is gone is no problem.
      (delete-file b)
      (should (equal (funcall search "stripes") '("a.txt")))
      (kill-buffer "*lifestream: search*"))))

(ert-deftest lifestream-worklog ()
  (require 'lifestream-worklog)
  (lifestream-tests--with-env
    (let* ((org-persist-directory (expand-file-name "persist" dir))
           (inhibit-message t) (answer t)
           (p (expand-file-name "p/" dir))
           (at (lambda (day hour) (+ (lifestream--day-start day) (* 3600 hour))))
           (add (lambda (time action kind file title &optional key)
                  (lifestream--store time action
                                     (list :key (or key file) :kind kind
                                           :file file :title title))))
           (today (current-time))
           (yesterday (time-subtract nil 86400)))
      ;; A project, so that files in its subdirectories belong together.
      (make-directory (concat p "src") t)
      (lifestream-tests--git p "init" "-q")
      (lifestream-mode 1)
      (lifestream-git-mode 1)
      (funcall add (funcall at -1 10) "save" "file" (concat p "src/a.el") "a.el")
      (funcall add (funcall at -1 11) "done" "done" (concat p "t.org") "Task" "org:1")
      ;; Looked at again today, which is not work.
      (funcall add (funcall at 0 0) "visit" "file" (concat p "src/a.el") "a.el")
      (funcall add (funcall at -1 12) "input" "agent" p "claude · Fix · it" "terminal:claude:1")
      (funcall add (funcall at -1 13) "input" "agent" p "pi · p · 0123abcd" "terminal:pi:2")
      (funcall add (funcall at -1 14) "send" "mail" "(sent)" "Hi → Ann" "gnus:1")
      (funcall add (funcall at -1 15) "visit" "web" "x.org" "Page" "eww:1")
      (funcall add (funcall at -1 15) "reminder" "web" "x.org" "Page" "eww:1")
      (funcall add (funcall at -1 16) "input" "terminal" p "shell" "terminal:shell:p")
      (cl-letf (((lifestream-provider-past (lifestream--provider 'git))
                 (lambda (&rest _)
                   (list (list :id "c" :time (funcall at -1 9) :title "Commit" :file p)
                         (list :id "d" :time (funcall at -3 9) :title "Old" :file p))))
                ((symbol-function 'y-or-n-p) (lambda (&rest _) answer)))
        (with-temp-buffer
          (org-mode)
          (insert "Mine\n* Thoughts\nText")
          (lifestream-worklog yesterday yesterday)
          (let ((text (concat "Mine\n* Thoughts\nText\n* Worklog\n** p\n"
                              "- DONE [[file:" (abbreviate-file-name p) "t.org][Task]]\n"
                              "- [[lifestream:git:c::" (abbreviate-file-name p) "][Commit]]\n"
                              "- Agents: [[lifestream:terminal:claude:1::"
                              (abbreviate-file-name p) "][Fix · it]] (claude); 1 unnamed\n"
                              "- Files: [[file:" (abbreviate-file-name p) "src/a.el][a.el]]\n"
                              "** Other\n- Mail sent: Hi → Ann\n")))
            (setq text (string-replace
                        (concat "[[file:" (abbreviate-file-name p) "t.org][Task]]")
                        "Task" text))
            (should (equal text (buffer-string)))
            ;; Again: only its own heading changes.
            (goto-char (point-max))
            (insert "* After\nkeep\n")
            (lifestream-worklog yesterday yesterday)
            (should (equal (concat text "* After\nkeep\n") (buffer-string)))
            (setq answer nil)
            (should-error (lifestream-worklog yesterday yesterday) :type 'user-error)
            (should (equal (concat text "* After\nkeep\n") (buffer-string)))
            ;; A range of days, and a day without work.
            (setq answer t)
            (lifestream-worklog (time-subtract nil (* 4 86400)) yesterday)
            (should (string-match-p "\\[Old\\]\\]\n.*\\[Commit\\]\\]\n" (buffer-string)))
            (should-error (lifestream-worklog today today) :type 'user-error)
            (should (string-search "Commit" (buffer-string)))))
        ;; Under a heading of another level, keeping its properties.
        (with-temp-buffer
          (org-mode)
          (insert "* Day\n** Worklog\n:PROPERTIES:\n:A: b\n:END:\n* Next\n")
          (lifestream-worklog yesterday yesterday)
          (should (string-match-p ":END:\n\\*\\*\\* p\n\\(?:.*\n\\)+\\* Next\n\\'"
                                  (buffer-string))))
        (with-temp-buffer
          (should-error (lifestream-worklog yesterday yesterday)
                        :type 'user-error))))))

(defvar denote-directory)
(defvar denote-journal-directory)

(ert-deftest lifestream-worklog-journal-day ()
  (skip-unless (require 'denote-journal nil t))
  (require 'lifestream-worklog)
  (let* ((dir (file-name-as-directory (make-temp-file "lifestream" t)))
         (denote-directory dir) (denote-journal-directory dir)
         (day (lambda (file)
                (with-temp-buffer
                  (setq buffer-file-name (concat dir file))
                  (prog1 (format-time-string "%F" (lifestream-worklog--day))
                    (setq buffer-file-name nil))))))
    (unwind-protect
        (progn
          (should (equal "2026-12-10" (funcall day "20261210T022711--x__journal.org")))
          (should (equal (format-time-string "%F")
                         (funcall day "20261210T022711--x__work.org"))))
      (delete-directory dir t))))

(ert-deftest lifestream-live-updates ()
  (lifestream-tests--with-env
    (let ((file (lambda (name) (expand-file-name name dir)))
          (line (lambda () (buffer-substring (line-beginning-position) (line-end-position))))
          (draws 0))
      (lifestream-mode 1)
      (lifestream-tests--save (funcall file "a.txt"))
      (lifestream-tests--save (funcall file "b.txt"))
      (lifestream)
      (cl-letf* ((draw (symbol-function 'lifestream--draw))
                 ((symbol-function 'lifestream--draw)
                  (lambda (&rest args) (cl-incf draws) (apply draw args))))
        ;; Nothing new: do not redraw.
        (lifestream--update)
        (should (= draws 0))
        ;; Point is on the latest document, and follows.
        (should (string-search "b.txt" (funcall line)))
        (lifestream-tests--save (funcall file "c.txt"))
        (lifestream--update)
        (should (= draws 1))
        (should (string-search "c.txt" (funcall line)))
        ;; On another one, it stays there.
        (forward-line 2)
        (should (string-search "a.txt" (funcall line)))
        (lifestream-tests--save (funcall file "d.txt"))
        (lifestream--update)
        (should (string-search "a.txt" (funcall line)))
        (should (string-search "d.txt" (buffer-string)))
        ;; Also if another window is selected.
        (let ((window (selected-window)))
          (select-window (split-window))
          (switch-to-buffer "*scratch*")
          (lifestream-tests--save (funcall file "e.txt"))
          (lifestream--update)
          (should (equal (buffer-name) "*scratch*"))
          (with-selected-window window
            (should (string-search "e.txt" (buffer-string)))
            (should (string-search "a.txt" (funcall line))))
          (delete-window)
          (select-window window))
        ;; The past does not change, and it can be turned off.
        (setq draws 0)
        (lifestream-tests--save (funcall file "f.txt"))
        (let ((lifestream-auto-refresh nil)) (lifestream--update))
        (setq lifestream--as-of (- (float-time) 1000))
        (lifestream--update)
        (should (= draws 0))))))

(ert-deftest lifestream-links ()
  (require 'org)
  (lifestream-tests--with-env
    (let* ((opened nil)
           (provider (lifestream--provider 'git))
           (doc (lifestream--make-doc :key (cons provider "abc") :title "A [1] b"
                                      :file (concat dir "a b::c/")))
           (target (lifestream--link-target doc)))
      (cl-letf (((lifestream-provider-open provider)
                 (lambda (&rest args) (setq opened args) t)))
        (with-temp-buffer
          (org-mode)
          (insert (org-link-make-string target "A [1] b"))
          (goto-char (+ 3 (point-min)))
          (org-open-at-point)
          (should (equal opened (list "abc" (concat dir "a b::c/"))))
          (require 'ox-ascii)
          (should (string-match-p
                   "\\`A .*1.* b\n*\\'"
                   (org-export-string-as (buffer-string) 'ascii t
                                         '(:with-toc nil :with-author nil)))))
        (should-error (lifestream-follow-link "git") :type 'user-error)
        (should-error (lifestream-follow-link "nope:1::/x") :type 'user-error))
      ;; Plain files and those without a string for an ID.
      (should (equal "file:/x/y" (lifestream--link-target
                                  (lifestream--make-doc :key "/x/y" :file "/x/y"))))
      (should-not (lifestream--link-target
                   (lifestream--make-doc :key (cons provider (point-marker))
                                         :file "/x"))))))

(ert-deftest lifestream-search-mail ()
  (skip-unless (and (executable-find "mu") (executable-find "notmuch")))
  (require 'lifestream-search)
  (lifestream-tests--with-env
    (let* ((default-directory dir)
           (process-environment
            (append (list (concat "HOME=" dir) (concat "XDG_CACHE_HOME=" dir "cache")
                          (concat "NOTMUCH_CONFIG=" dir "nm") "MAILDIR" "MUHOME")
                    process-environment))
           (mail (lambda (box n from subject body)
                   (dolist (sub '("cur" "new" "tmp"))
                     (make-directory (format "%sMail/%s/%s" dir box sub) t))
                   (let ((coding-system-for-write 'utf-8-unix))
                     (write-region
                      (format "From: %s\nTo: me@x.org\nSubject: %s\nMessage-ID: <%d@x>\nDate: Mon, %d Nov 2026 10:00:00 +0000\nContent-Type: text/plain; charset=utf-8\n\n%s\n"
                              from subject n n body)
                      nil (format "%sMail/%s/cur/%d:2,S" dir box n)))))
           (run (lambda (&rest args)
                  (should (eql 0 (apply #'call-process (car args) nil nil nil (cdr args))))))
           (search (lambda (&rest args)
                     (apply #'lifestream-search args)
                     (with-timeout (10 (ert-fail "Search did not finish"))
                       (while lifestream-search--processes
                         (accept-process-output nil 0.01)))
                     (should-not lifestream-search--errors)
                     (sort (mapcar (lambda (found)
                                     (concat (lifestream-doc-title (car found)) " "
                                             (lifestream-doc-file (car found))))
                                   (hash-table-values lifestream-search--found))
                           #'string<))))
      (funcall mail "INBOX" 2 "Ann <a@x.org>" "One" "The zebra is here.")
      (funcall mail "work" 3 "b@x.org" "Two" "zebra \"quoted words\"")
      (write-region (format "[database]\npath=%sMail\n[new]\ntags=inbox;unread\n" dir)
                    nil (concat dir "nm"))
      (funcall run "mu" "init" (format "--maildir=%sMail" dir))
      (funcall run "mu" "index")
      (funcall run "notmuch" "new")
      (lifestream-mode 1)
      (lifestream-mu4e-mode 1)
      (should (equal (funcall search "zebra") '("One ← Ann INBOX" "Two ← b@x.org work")))
      (should (equal (funcall search "zebra quoted") '("Two ← b@x.org work")))
      (should (equal (funcall search "\"quoted words\"") '("Two ← b@x.org work")))
      (should (equal (funcall search "zebra in:inbox") '("One ← Ann INBOX")))
      (should-not (funcall search "nothing"))
      (should-not (funcall search "zebra" dir))
      ;; The same mail in two programs is one document.
      (lifestream-notmuch-mode 1)
      (should (= 2 (length (funcall search "zebra"))))
      (lifestream-mu4e-mode -1)
      (should (equal (funcall search "zebra") '("One ← Ann inbox" "Two ← b@x.org inbox")))
      (should-not (funcall search "nothing"))
      (funcall search "zebra")
      (lifestream-search-next 1)
      (should (equal "notmuch:2@x" (lifestream-doc-key (lifestream--document-at-point))))
      (should (= 2 (decoded-time-day (decode-time (lifestream-doc-time
                                                   (lifestream--document-at-point))))))
      (kill-buffer "*lifestream: search*")
      (let ((lifestream-mail-search-limit 1))
        (should (equal (funcall search "zebra") '("Two ← b@x.org inbox"))))
      ;; Files that are gone cause warnings.
      (delete-file (concat dir "Mail/work/cur/3:2,S"))
      (should (equal (funcall search "zebra") '("One ← Ann inbox")))
      (kill-buffer "*lifestream: search*")
      (should-not (cl-some (lambda (buffer)
                             (string-prefix-p " *lifestream search" (buffer-name buffer)))
                           (buffer-list)))
      ;; Bytes that are not text.
      (with-temp-buffer
        (insert "Warning: x\n[{\"a\": \"b" (string-to-multibyte "\xe4") "\"}]")
        (should (equal (lifestream-mail-read-json) '(((a . "b\N{REPLACEMENT CHARACTER}")))))))))

(ert-deftest lifestream-search-shows-results-early ()
  (require 'lifestream-search)
  (lifestream-tests--with-env
    (let ((provider (lifestream--provider 'eww))
          (go (concat dir "go")) (inhibit-message t))
      (lifestream-mode 1)
      (lifestream-eww-mode 1)
      (dolist (n '(1 2 3))
        (lifestream-record 'eww "visit" (list :id (format "http://x/%d" n) :file "x"
                                              :title (format "Zebra %d" n))))
      (cl-letf (((lifestream-provider-search provider)
                 (lambda (&rest _)
                   (list (cons (list "sh" "-c" (format "until [ -e '%s' ]; do sleep 0.02; done" go))
                               (lambda ()
                                 (list (list (list :id "late" :title "Late" :file "x"
                                                   :recorded t
                                                   :time (+ 100 (float-time)))))))))))
        (lifestream-search "zebra")
        (with-timeout (5 (ert-fail "No early results"))
          (while (not (string-search "Zebra 1" (buffer-string))) (sleep-for 0.01)))
        (should lifestream-search--processes)
        (should (string-search "Searching…" (buffer-string)))
        ;; Moving is not undone when the rest arrives.
        (lifestream-search-next 1)
        (let ((title (lifestream-doc-title (lifestream--document-at-point))))
          (write-region "" nil go)
          (with-timeout (5 (ert-fail "Search did not finish"))
            (while lifestream-search--processes (accept-process-output nil 0.01)))
          (should (string-search "Late" (buffer-string)))
          (should-not (string-search "Searching…" (buffer-string)))
          (should (equal title (lifestream-doc-title (lifestream--document-at-point))))))
      (kill-buffer "*lifestream: search*"))))

(ert-deftest lifestream-exclusion-test-remembers ()
  (let ((calls 0))
    (cl-letf (((symbol-function 'lifestream--excluded-p)
               (lambda (file) (cl-incf calls) (equal file "b"))))
      (let ((test (lifestream--exclusion-test)))
        (should (equal '(nil t nil t) (mapcar test '("a" "b" "a" "b"))))
        (should (= calls 2))))))

(defun lifestream-tests--search-text (q &optional f) (lifestream-search q nil f) (while lifestream-search--processes (accept-process-output nil 0.05)) (buffer-substring-no-properties (point-min) (point-max)))

(ert-deftest lifestream-saving-keeps-entries-in-file ()
  (lifestream-tests--with-env (require 'lifestream-org) (lifestream-mode 1) (lifestream-org-mode 1)
    (let ((f (expand-file-name "t.org" dir)))
      (lifestream-record 'org "done" (list :id "(path \"Task\")" :kind "done" :file f :title "Task"))
      (lifestream-tests--save f "* Task\n")
      (should (equal (sort (mapcar #'lifestream-doc-title (lifestream-tests--docs)) #'string<) '("Task" "t.org"))))))

(ert-deftest lifestream-search-until ()
  (lifestream-tests--with-env (lifestream-mode 1)
    (let ((f (expand-file-name "a.txt" dir)))
      (lifestream-tests--save f "needle") (lifestream-tests--docs)
      (sqlite-execute (lifestream--db) "INSERT INTO events (document,time,action) SELECT id, ?, 'save' FROM documents" (list (- (float-time) (* 3 86400))))
      (should (string-match-p "a\\.txt" (lifestream-tests--search-text "needle")))
      (should (string-match-p "a\\.txt" (lifestream-tests--search-text "needle until:2d")))
      (should (string-match-p "a\\.txt" (lifestream-tests--search-text "needle" "until:2d"))))))

(ert-deftest lifestream-titles-are-one-line ()
  (lifestream-tests--with-env (lifestream-mode 1)
    (lifestream-defprovider tests-lines "x" :kind "k") (lifestream-tests-lines-mode 1)
    (lifestream-record 'tests-lines "x" (list :id "1" :title "one\ntwo" :file "/p/"))
    (lifestream)
    (should-not (string-match-p "one\ntwo" (buffer-string)))))

(ert-deftest lifestream-snooze-done-agenda-entry ()
  (lifestream-tests--with-env (require 'org) (require 'lifestream-org-agenda) (lifestream-mode 1)
    (let* ((f (expand-file-name "t.org" dir)) (m (progn (write-region "* DONE Task\n" nil f) (with-current-buffer (find-file-noselect f) (org-mode) (copy-marker 1)))))
      (lifestream-org-agenda-mode 1) (lifestream)
      (let ((inhibit-read-only t) (doc (lifestream--live-doc (lifestream--provider 'org-agenda) (list :id m :kind "scheduled" :file f :title "Task" :time (+ 9000 (float-time))))))
        (erase-buffer) (insert (propertize "x\n" 'lifestream-document doc)) (goto-char 1)
        (ignore-errors (lifestream-snooze (+ 90000 (float-time)))))
      (should-not (caar (sqlite-select (lifestream--db) "SELECT key FROM documents WHERE key LIKE 'org-agenda:%'"))))))

(ert-deftest lifestream-terminal-resumes-in-own-directory ()
  (lifestream-tests--with-env (require 'lifestream-terminal)
    (let* ((id "11111111-2222-3333-4444-555555555555") (sub (expand-file-name "repo/sub/" dir)) (repo (expand-file-name "repo/" dir)) used)
      (make-directory sub t) (make-directory (expand-file-name ".git" repo))
      (let ((log (expand-file-name (format "none/projects/x/%s.jsonl" id) dir)))
        (make-directory (file-name-directory log) t)
        (write-region (format "{\"cwd\":\"%s\",\"timestamp\":\"2026-01-01T00:00:00Z\"}\n" (directory-file-name sub)) nil log))
      (let* ((lifestream-terminal-function (lambda () (setq used default-directory) (get-buffer-create " *lifestream tests*")))
             (doc (car (lifestream-terminal--past (float-time) 5 nil))))
        (lifestream-terminal--open (plist-get doc :id) (plist-get doc :file))
        (should (equal used sub))))))

(ert-deftest lifestream-search-empty-repository ()
  (lifestream-tests--with-env (require 'lifestream-git) (lifestream-mode 1) (lifestream-git-mode 1)
    (let ((default-directory dir)) (call-process "git" nil nil nil "init" "-q"))
    (lifestream-tests--save (expand-file-name "a.txt" dir) "needle")
    (should-not (string-match-p "git:" (lifestream-tests--search-text "needle")))))

(ert-deftest lifestream-search-documents-in-same-file ()
  (with-temp-buffer (insert "/f\0" "1:foo\n/f\0" "2:bar\n") (goto-char 1)
    (let ((d (lambda (i) (lifestream--make-doc :id i :key "k" :file "/f"))))
      (should (equal '(2 2) (mapcar (lambda (x) (length (cdr x))) (lifestream-search--found-files (list (funcall d 1) (funcall d 2)) '("foo" "bar"))))))))

(ert-deftest lifestream-agent-logs-unicode-directory ()
  (lifestream-tests--with-env
    (let ((log (expand-file-name "l" dir))) (let ((coding-system-for-write 'utf-8)) (write-region "{\"cwd\":\"/tmp/笔记\",\"timestamp\":\"2026-01-01T00:00:00Z\"}\n" nil log))
      (should (equal "/tmp/笔记/" (car (lifestream-agent-logs--read log nil)))))))

(defun lifestream-tests--agy-database (dir rows)
  "Create the database of Antigravity in DIR with ROWS.
Each is a list of ID, URIs, title, ID of the parent, and indexed title."
  (make-directory dir t)
  (let ((db (sqlite-open (expand-file-name "conversation_summaries.db" dir))))
    (sqlite-execute db "CREATE TABLE conversation_summaries
      (conversation_id, workspace_uris, title, preview, parent_conversation_id)")
    (sqlite-execute db "CREATE TABLE conversations_fts
      (conversation_id, chunk_index, title)")
    (pcase-dolist (`(,id ,uris ,title ,parent ,indexed) rows)
      (sqlite-execute db "INSERT INTO conversation_summaries VALUES (?,?,?,'typed',?)"
                      (list id uris title parent))
      (sqlite-execute db "INSERT INTO conversations_fts VALUES (?,-1,?)"
                      (list id indexed)))
    (sqlite-close db)))

(ert-deftest lifestream-agent-logs-antigravity ()
  (lifestream-tests--with-env
    (let* ((agy (concat dir "agy/"))
           (work (file-name-as-directory (expand-file-name "论 文" dir)))
           (uri (json-serialize
                 (vector "vscode-remote://x/y"
                         (concat "file://" dir "%E8%AE%BA%20%E6%96%87"))))
           (id (lambda (n) (format "%08d-0000-0000-0000-000000000000" n)))
           (log (lambda (n) (format "%sbrain/%s/.system_generated/logs/transcript_full.jsonl"
                                    agy (funcall id n))))
           (start (format-time-string "%FT%TZ" (- (float-time) 1000) t))
           (search
            (lambda (word)
              (let* ((words (list word))
                     (job (car (lifestream-agent-logs-search
                                words nil #'lifestream-agent-session-id))))
                (with-temp-buffer
                  (apply #'call-process (caar job) nil '(t nil) nil (cdar job))
                  (goto-char (point-min))
                  (funcall (cdr job)))))))
      (require 'lifestream-search)
      (make-directory work)
      (lifestream-tests--agy-database
       agy `((,(funcall id 1) ,uri "标题" "" "Old")
             (,(funcall id 2) "[\"file:///gone/away\"]" "" "" "Indexed")
             (,(funcall id 3) ,uri "" ,(funcall id 1) "")
             (,(funcall id 4) ,uri "" "" "")
             (,(funcall id 5) "[]" "Nowhere" "" "")))
      (dolist (n '(1 2 3 5 6))
        (lifestream-tests--log
         (funcall log n)
         `((:step_index 0 :source "USER_EXPLICIT" :type "USER_INPUT" :created_at ,start
            :content "<USER_REQUEST>\nfix \"it\"\n</USER_REQUEST>\n<ADDITIONAL_METADATA>\nmetaish\n</ADDITIONAL_METADATA>")
           (:step_index 1 :source "MODEL" :type "PLANNER_RESPONSE" :created_at ,start
            :content "用树解析器" :thinking "hidden"
            :tool_calls [(:name "x" :args (:content "toolish"))])
           (:step_index 2 :source "MODEL" :type "GENERIC" :created_at ,start
            :content "printed"))
         (* 100 n)))
      (lifestream-mode 1)
      (lifestream-terminal-mode 1)
      (let ((lifestream--visits t) (lifestream--limit 20))
        ;; Not those of subagents, without a log, or without a directory.
        (should (equal (mapcar #'lifestream-doc-title (lifestream--past))
                       '("agy · 标题" "agy · Indexed"))))
      (should (equal work (lifestream-agent-logs-directory "agy" (funcall id 1))))
      (should (equal "标题" (lifestream-agent-logs-find-name "agy" (funcall id 1))))
      (should (equal (funcall id 1) (lifestream-agent-logs-running
                                     "agy" work (- (float-time) 500))))
      (should (equal "agy --conversation abc"
                     (lifestream-agent-logs-resume-command "agy" "abc")))
      (should (equal (cdr (assoc (funcall id 1) (funcall search "\"it\"")))
                     '(("you" . "fix \"it\""))))
      (should (equal (cdr (assoc (funcall id 2) (funcall search "解析")))
                     '(("agent" . "用树解析器"))))
      (dolist (word '("metaish" "hidden" "toolish" "printed"))
        (should-not (funcall search word))))))

(ert-deftest lifestream-header-line-percent ()
  (with-temp-buffer (lifestream-view-mode) (setq lifestream--directory "/a%b/") (should (string-match-p "a%%b" (lifestream--header-line)))))

(ert-deftest lifestream-forget-only-reminder ()
  (lifestream-tests--with-env (lifestream-mode 1)
    (let ((f (expand-file-name "a" dir))) (lifestream-tests--save f) (lifestream)
      (cl-letf (((symbol-function 'y-or-n-p) #'always)) (lifestream-snooze (+ 90000 (float-time)))
        (goto-char (point-min)) (while (not (get-text-property (point) 'lifestream-document)) (forward-line))
        (lifestream-forget) (should (= 1 (length (lifestream-tests--docs))))))))

(ert-deftest lifestream-menu-matches-keys ()
  "The menu offers each command under the key that it has in the stream."
  (should (eq (keymap-lookup lifestream-view-mode-map "?") #'lifestream-menu))
  (dolist (key '("RET" "o" "h" "z" "D" "." "j" "m" "f" "a" "+" "-"
                 "/" "w" "i" "v" "b" "s" "S" "G" "P"))
    (let ((suffix (transient-get-suffix 'lifestream-menu key)))
      (should (eq (plist-get (cdr suffix) :command)
                  (keymap-lookup lifestream-view-mode-map key))))))

(provide 'lifestream-tests)
;;; lifestream-tests.el ends here
