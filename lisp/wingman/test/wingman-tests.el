;;; wingman-tests.el --- Tests for Wingman  -*- lexical-binding: t; -*-

;; emacs -Q --batch -L lisp/wingman -l lisp/wingman/test/wingman-tests.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'wingman)

(defmacro wingman-tests-with (&rest body)
  "Run BODY in a fresh project, with fast pacing."
  (declare (indent 0))
  `(let* ((root (file-name-as-directory (file-truename (make-temp-file "wingman" t))))
          (default-directory root)
          (wingman-directory (expand-file-name "state/" root))
          (wingman-pacing 'fast) (wingman-hold-timeout 2) (wingman-preview-hold 0.1)
          (wingman--state 'running) (wingman-shell-delay 0.3)
          wingman--held wingman--queue wingman--current wingman--events
          wingman--timeline wingman--edits wingman--scene)
     (unwind-protect (progn ,@body)
       (dolist (b (buffer-list))
         (when (or (buffer-local-value 'wingman-shell--root b)
                   (and (buffer-file-name b) (file-in-directory-p (buffer-file-name b) root)))
           (when-let* ((p (get-buffer-process b))) (delete-process p))
           (with-current-buffer b (set-buffer-modified-p nil))
           (kill-buffer b)))
       (delete-directory root t))))

(defun wingman-tests-start (root tool &rest args)
  "Call TOOL with the plist ARGS.  Return a cell which receives (TEXT . ERROR)."
  (let ((cell (list nil)))
    (wingman-dispatch tool (cons '(reason . "test")
                                 (cl-loop for (k v) on args by #'cddr
                                          collect (cons (intern (substring (symbol-name k) 1)) v)))
                      root 'test (lambda (text error) (setcar cell (cons text error))))
    cell))

(defun wingman-tests-wait (cell)
  (with-timeout (10 (error "No reply"))
    (while (not (car cell)) (accept-process-output nil 0.02)))
  (car cell))

(defun wingman-tests-call (&rest args)
  (wingman-tests-wait (apply #'wingman-tests-start args)))

(defun wingman-tests-file (name text)
  "Create the file NAME with TEXT and return a buffer visiting it."
  (write-region text nil name nil 'quiet)
  (find-file-noselect name))

(defun wingman-tests-tick (buffer)
  (with-current-buffer buffer (buffer-chars-modified-tick)))

;;;; Editing

(ert-deftest wingman-edit-applies-and-undoes-in-one-step ()
  (wingman-tests-with
    (let ((b (wingman-tests-file "a.txt" "one\ntwo\nthree\n")))
      (with-current-buffer b (buffer-enable-undo) (goto-char (point-max)))
      (should-not (cdr (wingman-tests-call root "emacs_edit_buffer" :buffer "a.txt"
                                           :old_text "one\ntwo\n" :new_text "one\n2\n2.5\n"
                                           :tick (wingman-tests-tick b))))
      (with-current-buffer b
        (should (equal (buffer-string) "one\n2\n2.5\nthree\n"))
        (should (eobp))
        (should-not (buffer-modified-p))
        (undo-only 1)
        (should (equal (buffer-string) "one\ntwo\nthree\n"))))))

(ert-deftest wingman-edit-user-wins-during-preview ()
  (wingman-tests-with
    (let* ((wingman-pacing 'watch)
           (b (wingman-tests-file "a.txt" "one\ntwo\nthree\n"))
           (cell (wingman-tests-start root "emacs_edit_buffer" :buffer "a.txt" :old_text "two"
                                      :new_text "2" :tick (wingman-tests-tick b))))
      (with-current-buffer b (goto-char 6) (insert "X"))
      (should (cdr (wingman-tests-wait cell)))
      (with-current-buffer b
        (should (equal (buffer-string) "one\ntXwo\nthree\n"))
        (should-not (cl-some (lambda (o) (overlay-get o 'after-string))
                             (overlays-in (point-min) (point-max))))))))

(ert-deftest wingman-edit-elsewhere-is-no-conflict-and-not-saved ()
  (wingman-tests-with
    (let* ((wingman-pacing 'watch)
           (b (wingman-tests-file "a.txt" "one\ntwo\nthree\n"))
           (cell (wingman-tests-start root "emacs_edit_buffer" :buffer "a.txt" :old_text "two"
                                      :new_text "2" :tick (wingman-tests-tick b))))
      (with-current-buffer b (goto-char 1) (insert "zero\n"))
      (let ((reply (wingman-tests-wait cell)))
        (should-not (cdr reply))
        (should (string-search "NOT saved" (car reply))))
      (with-current-buffer b
        (should (buffer-modified-p))
        (should (equal (buffer-string) "zero\none\n2\nthree\n"))))))

(ert-deftest wingman-edit-refuses-ambiguous-and-unread ()
  (wingman-tests-with
    (let ((b (wingman-tests-file "a.txt" "x\nx\n")))
      (should (cdr (wingman-tests-call root "emacs_edit_buffer" :buffer "a.txt" :old_text "x" :new_text "y")))
      (should (cdr (wingman-tests-call root "emacs_edit_buffer" :buffer "a.txt" :old_text "x"
                                       :new_text "y" :tick (wingman-tests-tick b))))
      (should-not (cdr (wingman-tests-call root "emacs_edit_buffer" :buffer "a.txt" :old_text "x"
                                           :new_text "y" :line 2 :tick (wingman-tests-tick b))))
      (should (equal (with-current-buffer b (buffer-string)) "x\ny\n")))))

(ert-deftest wingman-reports-user-changes-to-agent-text ()
  (wingman-tests-with
    (wingman-tests-call root "emacs_edit_buffer" :buffer "n.txt" :old_text "" :new_text "hello\n")
    (with-current-buffer (find-buffer-visiting "n.txt") (goto-char 3) (insert "ZZ"))
    (should (string-search "heZZllo" (car (wingman-tests-call root "emacs_read_buffer" :buffer "n.txt"))))
    (should-not (string-search "[Meanwhile]" (car (wingman-tests-call root "emacs_read_buffer" :buffer "n.txt"))))))

;;;; Boundaries and control

(ert-deftest wingman-private-files-stay-private ()
  (wingman-tests-with
    (write-region "secret" nil ".env" nil 'quiet)
    (write-region "secret here" nil "ok.txt" nil 'quiet)
    (make-symbolic-link "/etc/passwd" "link")
    (dolist (name '(".env" "link" "/etc/passwd" "../x"))
      (should (cdr (wingman-tests-call root "emacs_read_buffer" :buffer name))))
    (let ((reply (car (wingman-tests-call root "emacs_search" :kind "grep" :query "secret"))))
      (should (string-search "ok.txt:1:" reply))
      (should-not (string-search ".env" reply)))))

(ert-deftest wingman-pause-holds-then-expires-for-good ()
  (wingman-tests-with
    (wingman-tests-file "a.txt" "one\n")
    (wingman-pause)
    (let ((cell (wingman-tests-start root "emacs_read_buffer" :buffer "a.txt")))
      (sleep-for 0.2)
      (should-not (car cell))
      (wingman-continue)
      (should-not (cdr (wingman-tests-wait cell))))
    (wingman-pause)
    (should (cdr (wingman-tests-call root "emacs_edit_buffer" :buffer "new.txt" :old_text "" :new_text "x")))
    (wingman-continue)
    (sleep-for 0.3)
    (should-not (file-exists-p "new.txt"))))

(ert-deftest wingman-step-waits-for-approval ()
  (wingman-tests-with
    (let* ((wingman-pacing 'step)
           (cell (wingman-tests-start root "emacs_edit_buffer" :buffer "n.txt" :old_text "" :new_text "x\n")))
      (with-timeout (5 (error "It never asked"))
        (while (not (and wingman--current (wingman-call-approve wingman--current)))
          (accept-process-output nil 0.02)))
      (should-not (file-exists-p "n.txt"))
      (wingman-step)
      (should-not (cdr (wingman-tests-wait cell)))
      (should (file-exists-p "n.txt")))))

(ert-deftest wingman-take-over-and-hand-back ()
  (wingman-tests-with
    (let ((b (wingman-tests-file "a.txt" "one\n")) (wingman--roots (list root)))
      (wingman-take-over)
      (should (cdr (wingman-tests-call root "emacs_edit_buffer" :buffer "a.txt" :old_text "one"
                                       :new_text "1" :tick (wingman-tests-tick b))))
      (with-current-buffer b (goto-char (point-max)) (insert "mine\n"))
      (wingman-hand-back "go on")
      (let ((reply (car (wingman-tests-call root "emacs_read_buffer" :buffer "a.txt"))))
        (should (string-search "+mine" reply))
        (should (string-search "go on" reply))))))

(ert-deftest wingman-events-stay-in-their-project ()
  (wingman-tests-with
    (let* ((one (expand-file-name "one/" root)) (two (expand-file-name "two/" root))
           (wingman--roots nil)
           (look (lambda (root) (car (wingman-tests-call root "emacs_read_buffer" :buffer "a.txt")))))
      (dolist (r (list one two))
        (make-directory r)
        (wingman-tests-file (expand-file-name "a.txt" r) "old\n")
        (wingman-tests-call r "emacs_edit_buffer" :buffer "n.txt" :old_text "" :new_text "hello\n"))
      ;; What the user changes, runs and says in one is not for two.
      (with-current-buffer (find-buffer-visiting (expand-file-name "n.txt" one))
        (goto-char 3) (insert "ZZ")
        (wingman-note "a hint"))
      (with-current-buffer (wingman-shell-buffer one)
        (with-timeout (5) (while (not wingman-shell--ready) (accept-process-output nil 0.02)))
        (goto-char (point-max))
        (insert "echo mine")
        (comint-send-input)
        (with-timeout (5) (while (wingman-shell--busy-p) (accept-process-output nil 0.02))))
      (should-not (string-search "[Meanwhile]" (funcall look two)))
      (let ((reply (funcall look one)))
        (dolist (text '("heZZllo" "a hint" "echo mine"))
          (should (string-search text reply))))
      (should-not (string-search "[Meanwhile]" (funcall look one)))
      ;; Both hear that they may go on, each about its own files.
      (wingman-take-over)
      (with-current-buffer (find-buffer-visiting (expand-file-name "a.txt" one))
        (goto-char (point-max)) (insert "mine\n")
        (wingman-hand-back "use tabs"))
      (let ((reply (funcall look two)))
        (should (string-search "handed control back" reply))
        (should-not (string-search "+mine" reply))
        (should-not (string-search "use tabs" reply)))
      (let ((reply (funcall look one)))
        (should (string-search "+mine" reply))
        (should (string-search "use tabs" reply))))))

;;;; The agent's window

(defmacro wingman-tests-with-window (&rest body)
  "Run BODY with two windows of the user, MINE selected and BELOW."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'frame-initial-p) #'ignore))
     (let* ((wingman--follow t) (wingman-pacing 'watch)
            (a (get-buffer-create "wm-a")) (b (get-buffer-create "wm-b")))
       (delete-other-windows)
       (switch-to-buffer "*scratch*")
       (let* ((mine (selected-window)) (below (split-window mine nil 'below)))
         (ignore below)
         (unwind-protect (progn ,@body)
           (when-let* ((w (wingman--window))) (wingman--delete-window w))
           (when (window-live-p mine) (select-window mine))
           (delete-other-windows))))))

(ert-deftest wingman-window-is-separate ()
  (wingman-tests-with-window
    (let ((window (wingman-show a)))
      (should (window-parameter window 'window-side))
      (should (eq window (wingman-show b)))
      (should (eq (window-buffer window) b))
      (should (eq (selected-window) mine))
      (dolist (w (list mine below))
        (should (equal (buffer-name (window-buffer w)) "*scratch*")))
      (should-not (eq window (display-buffer "*Messages*" '(nil (inhibit-same-window . t)))))
      (delete-other-windows mine)
      (should (window-live-p window))
      (select-window window)
      (should-not (wingman-show a))
      (should (eq (window-buffer window) b)))))

(ert-deftest wingman-window-survives-restored-layout ()
  (wingman-tests-with-window
    (wingman-show a)
    (let ((state (window-state-get (frame-root-window) t)) (count (length (window-list))))
      (wingman--delete-window (wingman--window))
      (delete-other-windows)
      (window-state-put state (frame-root-window))
      (should (wingman--window))
      (should (wingman-show b))
      (should (= count (length (window-list)))))))

(ert-deftest wingman-window-closed-by-user-stays-closed ()
  (wingman-tests-with-window
    (delete-window (wingman-show a))
    (should-not (wingman--window))
    (should-not (wingman-show b))
    (wingman-toggle-follow)
    (should (wingman-show b))))

(ert-deftest wingman-window-failure-does-not-stop-work ()
  (wingman-tests-with
    (cl-letf (((symbol-function 'wingman--window) (lambda () (error "Broken"))))
      (let ((debug-on-error nil) (wingman-pacing 'watch) (wingman--follow t))
        (wingman-tests-file "a.txt" "one")
        (with-demoted-errors "%S" (wingman-show (get-buffer "a.txt") 1))
        (should-not (cdr (wingman-tests-call root "emacs_read_buffer" :buffer "a.txt")))))))

(ert-deftest wingman-window-side-depends-on-room ()
  (cl-letf (((symbol-function 'frame-width) (lambda (&rest _) 200)))
    (let ((wingman-window-min-columns 90)) (should (eq (wingman--side) 'right)))
    (let ((wingman-window-min-columns 150)) (should (eq (wingman--side) 'bottom)))))

;;;; Shell and MCP

(ert-deftest wingman-shell-status-and-multiline ()
  (wingman-tests-with
    (let ((reply (car (wingman-tests-call root "emacs_shell_enter" :command "echo a; echo b\nfalse"))))
      (should (string-search "[exit 1" reply))
      (should (string-search "\na\nb" reply)))))

(ert-deftest wingman-shell-user-edits-the-command ()
  (wingman-tests-with
    (let* ((wingman-pacing 'watch)
           (cell (wingman-tests-start root "emacs_shell_enter" :command "echo agent"))
           (b (wingman-shell-find root "main")))
      (with-current-buffer b
        (with-timeout (5) (while (not wingman-shell--stage) (accept-process-output nil 0.02)))
        (goto-char (point-max))
        (insert " and-user")
        ;; Longer than the delay: it must not be sent by itself.
        (sleep-for 0.6)
        (should-not (car cell))
        (should-not wingman-shell--job)
        (goto-char (point-max))
        (comint-send-input))
      (let ((reply (car (wingman-tests-wait cell))))
        (should (string-search "\nagent and-user" reply))
        (should (string-search "changed your command" reply))))))

(ert-deftest wingman-shell-several-and-background ()
  (wingman-tests-with
    (let ((start (float-time)))
      (should (string-search "still running"
                             (car (wingman-tests-call root "emacs_shell_enter" :command "sleep 3; echo built"
                                                      :shell "build" :background t))))
      ;; Neither other shells nor edits wait for it.
      (should (string-search "\nhi" (car (wingman-tests-call root "emacs_shell_enter" :command "echo hi"))))
      (should-not (cdr (wingman-tests-call root "emacs_edit_buffer" :buffer "n.txt" :old_text "" :new_text "x")))
      (should (< (- (float-time) start) 3))
      (should (string-search "[other shell] build: sleep 3"
                             (car (wingman-tests-call root "emacs_shell_look"))))
      (let ((reply (car (wingman-tests-call root "emacs_shell_look" :shell "build" :wait 10))))
        (should (string-search "[exit 0" reply))
        (should (string-search "\nbuilt" reply))))
    (should (cdr (wingman-tests-call root "emacs_shell_look" :shell "none")))
    ;; Without anyone waiting, the end is reported later.
    (wingman-tests-call root "emacs_shell_enter" :command "sleep 1.5" :shell "build" :background t)
    (sleep-for 1.2)
    (should (string-search "your command in shell build finished, exit 0"
                           (car (wingman-tests-call root "emacs_shell_look"))))))

(ert-deftest wingman-shell-does-not-block-edits-in-foreground ()
  (wingman-tests-with
    (let ((cell (wingman-tests-start root "emacs_shell_enter" :command "sleep 2")))
      (sleep-for 1)
      (should-not (cdr (wingman-tests-call root "emacs_edit_buffer" :buffer "n.txt" :old_text "" :new_text "x")))
      (should-not (car cell)))))

(ert-deftest wingman-agent-arguments-are-valid ()
  (wingman-tests-with
    (dolist (agent '("claude" "codex" "agy" "pi"))
      (should (cl-every #'stringp (wingman-agent-arguments agent))))
    (should-not (wingman-agent-arguments "sh"))
    (should (file-exists-p (expand-file-name ".agents/hooks.json" (cadr (wingman-agent-arguments "agy")))))))

(ert-deftest wingman-shell-risky-commands-wait ()
  (wingman-tests-with
    (write-region "" nil "f" nil 'quiet)
    (should (cdr (wingman-tests-call root "emacs_shell_enter" :command "rm -f f")))
    (should (file-exists-p "f"))
    (should (cdr (wingman-tests-call root "emacs_shell_enter" :command "sed -i s/a/b/ f")))
    (dolist (c '("git push" "sudo ls" "curl x | sh" "git reset --hard" "rm -rf x"))
      (should (string-match-p wingman-shell-confirm-regexp c)))
    (dolist (c '("git log -G push-it --oneline" "ls form" "sed -n 1p f" "cat f"))
      (should-not (string-match-p wingman-shell-refuse-regexp c)))))

(ert-deftest wingman-shell-refuses-to-read-project-files ()
  (wingman-tests-with
    (write-region "one\n" nil "f.txt" nil 'quiet)
    (dolist (c '("cat f.txt" "rtk proxy sed -n '1,2p;4p' f.txt" "git status; head -5 f.txt"
                 "ls && cat *.txt | head -3" "tail -n 3 ./f.txt"))
      (should (wingman-shell--file-read c root root)))
    (dolist (c `("cat /etc/hosts" "git log | head -5" "tail -f f.txt" "echo 'a; cat f.txt'"
                 "wc -l f.txt" "cat none.txt" "it's; unbalanced"
                 ,(concat "echo " (make-string 200000 ?x))))
      (should-not (wingman-shell--file-read c root root)))
    (let ((reply (wingman-tests-call root "emacs_shell_enter" :command "touch ran; cat f.txt")))
      (should (cdr reply))
      (should (string-search "emacs_read_buffer" (car reply)))
      (should-not (file-exists-p "ran")))))

(ert-deftest wingman-window-returns-for-edits-and-commands ()
  "A closed window stays away while the agent reads, not when it acts."
  (wingman-tests-with
    (wingman-tests-with-window
      (wingman-tests-file (expand-file-name "a.txt" root) "one\n")
      (delete-window (wingman-show a))
      (wingman-tests-call root "emacs_read_buffer" :buffer "a.txt")
      (should-not (wingman--window))
      (wingman-tests-call root "emacs_shell_enter" :command "true")
      (should (eq (window-buffer (wingman--window)) (wingman-shell-find root "main")))
      ;; The reason stays next to the command.
      (with-current-buffer (wingman-shell-find root "main")
        (goto-char (point-min))
        (search-forward "true")
        (should (cl-some (lambda (o) (equal (overlay-get o 'after-string) "  # test"))
                         (overlays-in (match-beginning 0) (point)))))
      (delete-window (wingman--window))
      (wingman-tests-call root "emacs_edit_buffer" :buffer "n.txt" :old_text "" :new_text "x\n")
      (should (eq (window-buffer (wingman--window))
                  (find-buffer-visiting (expand-file-name "n.txt" root))))
      ;; Switching following off is for good.
      (wingman-toggle-follow)
      (wingman-tests-call root "emacs_shell_enter" :command "true")
      (should-not (wingman--window)))))

(ert-deftest wingman-slow-mode-does-one-thing-at-a-time ()
  (wingman-tests-with
    (wingman-tests-with-window
      (wingman-tests-file (expand-file-name "a.txt" root) "one\n")
      (let ((wingman-slow-pause 30) (wingman-hold-timeout 20) wingman--pause-timer)
        (unwind-protect
            (let (first second third)
              (wingman-slow-mode 1)
              (setq first (wingman-tests-start root "emacs_read_buffer" :buffer "a.txt")
                    second (wingman-tests-start root "emacs_read_buffer" :buffer "a.txt")
                    third (wingman-tests-start root "emacs_read_buffer" :buffer "a.txt"))
              ;; The agent has its answer at once, the next step waits.
              (should (car first))
              (sleep-for 0.3)
              (should-not (car second))
              (wingman-step)
              (should-not (cdr (wingman-tests-wait second)))
              (should-not (car third))
              ;; Switching it off releases the rest.
              (wingman-slow-mode -1)
              (should-not (cdr (wingman-tests-wait third)))
              (should-not wingman--current))
          (wingman-slow-mode -1))))))

(ert-deftest wingman-search-from-another-directory ()
  (wingman-tests-with
    (make-directory "sub")
    (write-region "needle\n" nil "sub/f.txt" nil 'quiet)
    (let ((cell (wingman-tests-start root "emacs_search" :kind "grep" :query "needle|x" :directory "sub"))
          (default-directory "/"))
      (should (string-search "sub/f.txt:1:" (car (wingman-tests-wait cell)))))))

(ert-deftest wingman-mcp-follows-the-switch ()
  "One bridge, from before the mode is on until after it is off."
  (wingman-tests-with
    (write-region "héllo 你好\n" nil "u.txt" nil 'quiet)
    (let* (wingman-mcp--server
           (out "")
           (p (make-process :name "bridge" :connection-type 'pipe :noquery t :coding 'utf-8
                            :command (list "python3" wingman-mcp-bridge "--socket" (wingman-mcp-socket))
                            :filter (lambda (_ s) (setq out (concat out s)))))
           (ask (lambda (message)
                  (setq out "")
                  (when message (process-send-string p (concat (json-serialize message) "\n")))
                  (with-timeout (10 (error "No answer to %s" message))
                    (while (not (string-suffix-p "\n" out)) (accept-process-output nil 0.05)))
                  (json-parse-string (car (split-string out "\n")) :object-type 'alist)))
           (count (lambda () (length (let-alist (funcall ask '((id . 1) (method . "tools/list")))
                                       .result.tools))))
           (read-file '((id . "b") (method . "tools/call")
                        (params . ((name . "emacs_read_buffer")
                                   (arguments . ((buffer . "u.txt") (reason . "r"))))))))
      (unwind-protect
          (progn
            (let-alist (funcall ask '((id . 0) (method . "initialize") (params . ((protocolVersion . "2025-06-18")))))
              (should .result.instructions))
            (process-send-string p "{\"method\":\"notifications/initialized\"}\n")
            (should (= (funcall count) 0))
            (should (eq t (let-alist (funcall ask read-file) .result.isError)))
            (setq out "")
            (wingman-mcp-start)
            (should (equal (alist-get 'method (funcall ask nil)) "notifications/tools/list_changed"))
            (should (= (funcall count) 8))
            (let-alist (funcall ask read-file)
              (should (string-search "héllo 你好" (alist-get 'text (aref .result.content 0)))))
            (setq out "")
            (wingman-mcp-stop)
            (should (equal (alist-get 'method (funcall ask nil)) "notifications/tools/list_changed"))
            (should (= (funcall count) 0)))
        (delete-process p)
        (wingman-mcp-stop)))))

(ert-deftest wingman-mcp-hook-refuses-only-while-on ()
  (wingman-tests-with
    (let* (wingman-mcp--server
           (hook (lambda (file)
                   (with-temp-buffer
                     (insert (json-serialize `((cwd . ,root) (tool_input . ((file_path . ,file))))))
                     (let ((process-environment (cons "CLAUDE_PROJECT_DIR" process-environment)))
                       (call-process-region nil nil "python3" t t nil wingman-mcp-bridge
                                            "--socket" (wingman-mcp-socket) "--hook"))
                     (string-search "deny" (buffer-string))))))
      (should-not (funcall hook "a.txt"))
      (wingman-mcp-start)
      (unwind-protect
          (progn (should (funcall hook "a.txt"))
                 (should-not (funcall hook "/etc/hosts")))
        (wingman-mcp-stop))
      (should-not (funcall hook "a.txt")))))

(provide 'wingman-tests)
;;; wingman-tests.el ends here
