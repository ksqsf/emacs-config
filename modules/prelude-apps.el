;;; -*- lexical-binding: t; -*-
;;; things that don't fit elsewhere
(use-package wakatime-mode
  ;; :when (not (eq system-type 'darwin))  ; wakatime can cause emacs to hang on macos
  :diminish ""
  :commands (global-wakatime-mode)
  :defer 3
  :config
  (global-wakatime-mode t))

;; eshell sends notifications when commands finished
;; stolen from https://blog.hoetzel.info/post/eshell-notifications/
(use-package alert
  :after (eshell)
  :commands (eshell-command-alert)
  :config
  (when (fboundp 'mac-do-applescript)
    (define-advice alert-osx-notifier-notify (:override (info))
      (mac-do-applescript (format "display notification %S with title %S"
				  (alert-encode-string (plist-get info :message))
				  (alert-encode-string (plist-get info :title))))
      (alert-message-notify info)))

  (alert-add-rule :status '(buried)
		  :mode 'eshell-mode
		  :style (if k|mac
			     'osx-notifier
			   'notifications))

  (defun eshell-command-alert (process status)
    (let* ((cmd (process-command process))
	   (buffer (process-buffer process))
	   (msg (format "%s: %s" (mapconcat 'identity cmd " ") status)))
      (if (string-prefix-p "finished" status)
	  (alert msg :buffer buffer :severity 'normal)
	(alert msg :buffer buffer :severity 'urgent))))
  (add-hook 'eshell-kill-hook #'eshell-command-alert))

;; cabon now sh
(use-package carbon-now-sh
  :commands (carbon-now-sh))

;; speed-type
(use-package speed-type
  :commands (speed-type-text speed-type-buffer))

;; telega
(use-package telega
  :commands (telega)
  :config
  (setq telega-avatar-workaround-gaps-for '(return t)))

;; google translate
(use-package google-translate
  :commands (google-translate-buffer google-translate-at-point)
  :config
  (define-advice google-translate-json-suggestion (:override (json))
    (let ((info (aref json 7)))
      (if (and info (> (length info) 0))
          (aref info 1)
        nil))))

(use-package treemacs
  :bind (("C-c t" . treemacs)
         ("M-0" . treemacs-select-window))
  :commands (treemacs)
  :config

  (setq treemacs-is-never-other-window t)

  ;; Add the name of the current workspace to the mode line
  (defun prelude-treemacs-mode-line ()
    '(" Treemacs " (:eval)))
  (setq treemacs-user-mode-line-format '(" Treemacs [" (:eval (treemacs-workspace->name (treemacs-current-workspace))) "] "))

  ;;
  (setq prelude-treemacs-default-workspace "Default")

  (defun -treemacs-get-workspace (name)
    (let ((workspaces (->> treemacs--workspaces
                           (--reject (eq it (treemacs-current-workspace)))
                           (--map (cons (treemacs-workspace->name it) it)))))
      (cdr (--first (string= (car it) name) workspaces))))

  (defun -treemacs-create-workspace (name)
    (treemacs-block
     (treemacs-return-if (treemacs--is-name-invalid? name)
       `(invalid-name ,name))
     (-when-let (ws (--first (string= name (treemacs-workspace->name it))
                             treemacs--workspaces))
       (treemacs-return `(duplicate-name ,ws)))
     (-let [workspace (treemacs-workspace->create! :name name)]
       (add-to-list 'treemacs--workspaces workspace :append)
       (treemacs--persist)
       (run-hook-with-args 'treemacs-create-workspace-functions workspace)
       `(success ,workspace))))

  (defun -treemacs-get-or-create-workspace (name)
    (or (--first (string= name (treemacs-workspace->name it))
                 treemacs--workspaces)
        (let ((res (-treemacs-create-workspace name)))
          (if (equal (car res) 'success)
              (cdr res)
            (error "Couldn't create workspace")))))

  (defun -treemacs-switch-to-workspace (ws)
    (setf (treemacs-current-workspace) ws)
    (treemacs--invalidate-buffer-project-cache)
    (treemacs--rerender-after-workspace-change)
    (run-hooks 'treemacs-switch-workspace-hook))

  (defun -treemacs-which-workspace ()
    "Which workspace does the current file belong to?"
    (--first (treemacs-is-path (buffer-file-name) :in-workspace it) (treemacs-workspaces)))

  ;; (setq current-file-ws (-treemacs-which-workspace))
  ;; (setq default-ws (-treemacs-get-or-create-workspace prelude-treemacs-default-workspace))

  ;;   (defun -treemacs-add-project-to-workspace-or-switch ()
  ;;     "Add the current project to the default workspace, or locate it if it's already known in a workspace.

  ;; The default workspace is specificied by `prelude-treemacs-default-workspace'"
  ;;     (let (current-file-ws (-treemacs-which-workspace))
  ;;       (if current-file-ws
  ;;           (progn
  ;;             (-treemacs-switch-to-workspace current-file-ws)
  ;;             (treemacs--follow))
  ;;         (let ((default-ws (-treemacs-get-or-create-workspace prelude-treemacs-default-workspace)))
  ;;           (message "I'm here!")
  ;;           (-treemacs-switch-to-workspace default-ws)
  ;;           (treemacs-display-current-project-exclusively)))))

  ;; (defun -treemacs-locate-project-if-in-workspace ()
  ;;   (let ((ws (-treemacs-which-workspace)))
  ;;     (when (and (not (null ws))
  ;;                (not (eq ws (treemacs-current-workspace))))
  ;;       (-treemacs-switch-to-workspace ws))))

  ;; (add-hook 'treemacs-mode-hook #'variable-pitch-mode)
  ;; (add-hook 'projectile-after-switch-project-hook #'-treemacs-add-project-to-workspace-or-switch)
  ;; (add-hook 'buffer-list-update-hook #'-treemacs-locate-project-if-in-workspace)

  (use-package treemacs-projectile
    :after (projectile)
    :demand t)

  (use-package treemacs-tab-bar
    :after (tab-bar)
    :demand t)

  (use-package treemacs-nerd-icons
    :demand t
    :config
    (treemacs-load-theme "nerd-icons"))

  (use-package treemacs-persp
    :after (persp-mode)
    :demand t))

(use-package pdf-tools
  :mode ("\\.pdf\\'" . pdf-view-mode)
  :config
  (pdf-tools-install)

  (use-package pdf-continuous-scroll-mode
    :disabled                           ; This mode barely does anything useful
    :vc (:fetcher github :repo "dalanicolai/pdf-continuous-scroll-mode.el")
    :hook (pdf-view-mode . pdf-continuous-scroll-mode)))



(use-package dash-at-point
  :commands (dash-at-point)
  :preface
  :bind (("M-g M-d" . dash-at-point)
         ("M-g d" . dash-at-point))
  :config
  (with-eval-after-load 'embark
    (define-key embark-symbol-map (kbd "d") 'dash-at-point)))

;; epub reader
(use-package nov
  :commands (nov-mode))

;; debbugs
(use-package debbugs
  :defer t)

(use-package ledger-mode
  :defer t)

;; world-clock
(setq world-clock-list
      '(("Asia/Chongqing" "China")
        ("Asia/Tokyo" "Japan")
        ("Europe/Berlin" "Germany")
        ("Europe/Paris" "France")
        ("America/New_York" "New York")
        ("America/Los_Angeles" "Los Angeles")))
;; Short names, and the times in one column whatever the day.
(setq world-clock-time-format "%a %e %b  %R  %Z")

;; Prettify the calendar: ISO week numbers at the left, today in bold,
;; and holidays marked.  The list of holidays is in private/.
(defun +calendar-week-number ()
  "Return the ISO week of the row of the calendar being drawn.
It is evaluated by `calendar-intermonth-text', with DAY, MONTH and
YEAR bound to a day of the row: the first of the month in its first row."
  (with-no-warnings
    (let* ((date (calendar-absolute-from-gregorian (list month day year)))
           (start (- date (mod (- (calendar-day-of-week (list month day year))
                                  calendar-week-start-day)
                               7)))
           (monday (+ start (mod (- 1 calendar-week-start-day) 7))))
      (propertize (format "%2d" (car (calendar-iso-from-absolute monday)))
                  'font-lock-face 'shadow))))

(with-eval-after-load 'calendar
  (setq calendar-intermonth-text '(+calendar-week-number)
        calendar-intermonth-header (propertize "Wk" 'font-lock-face 'shadow)
        calendar-mark-holidays-flag t)
  (set-face-attribute 'calendar-today nil :inherit '(bold warning))
  (add-hook 'calendar-today-visible-hook #'calendar-mark-today))

;; beancount
(use-package beancount
  :mode ("\\.beancount\\'" . beancount-mode)
  :bind ( :map beancount-mode-map
          ("C-c C-n" . outline-next-visible-heading)
          ("C-c C-p" . outline-previous-visible-heading)))

;; emms
(use-package emms
  :defer t
  :config
  (emms-all)
  (setq emms-player-list '(emms-player-mpv)
        emms-info-functions '(emms-info-native)))

;; eww
;; https://joshblais.com/blog/emacs-as-my-browser/
;; Mail uses shr, too.
(use-package shr
  :ensure nil
  :defer t
  :config
  (setq shr-indentation 4)
  (setq shr-max-inline-image-size '(800 . 600))
  ;; Prettify: lines of a readable length, larger headings, round bullets.
  (setq shr-max-width 80
        shr-bullet "• "
        shr-discard-aria-hidden t)
  (pcase-dolist (`(,face . ,height) '((shr-h1 . 1.5) (shr-h2 . 1.3) (shr-h3 . 1.15)
                                      (shr-h4 . 1.05) (shr-h5 . 1.0) (shr-h6 . 1.0)))
    (when (facep face)
      (set-face-attribute face nil :height height :weight 'bold))))

(defun +eww-prettify ()
  "Give the page of eww some air between lines."
  (setq-local line-spacing 0.15))

(use-package eww
  :ensure nil
  :defer t
  :hook (eww-mode . +eww-prettify))

;; lifestream (vibeslop)
(use-package lifestream
  :load-path "lisp/lifestream"
  :bind (("C-x l" . lifestream)
         (:map project-prefix-map
              ("l" . lifestream-project)))
  :hook (after-init . lifestream-mode)
  :config
  (setq lifestream-providers t
        lifestream-terminal-function #'lifestream-terminal-ghostel))

;; Bangumi (bgm.tv): your collection of anime, books, etc.
(use-package bangumi
  :ensure nil
  :commands (bangumi bangumi-season bangumi-airing bangumi-add bangumi-groups))

(provide 'prelude-apps)
