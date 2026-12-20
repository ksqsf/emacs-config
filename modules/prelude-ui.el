;;; -*- lexical-binding: t; -*-

;; Don't show useless UI elements
(menu-bar-mode 1)
(tool-bar-mode -1)

;; Frame resize
(setq frame-resize-pixelwise t)
(setq frame-inhibit-implied-resize t)

;; Frame title: "📄 init.el — 📁 .emacs.d"; ✏️ when there are unsaved
;; changes, 📋 for buffers not visiting a file
(defun +frame-title-dir ()
  "Short name of `default-directory' for the frame title."
  (let ((dir (abbreviate-file-name default-directory)))
    (if (equal dir "~/") "~"
      (file-name-nondirectory (directory-file-name dir)))))

(setq frame-title-format
      '((:eval (cond ((not buffer-file-name) "📋 ")
                     ((buffer-modified-p) "✏️ ")
                     (t "📄 ")))
        "%b"
        (:eval (let ((dir (+frame-title-dir)))
                 (unless (string-empty-p dir) (concat " — 📁 " dir))))))
(setq icon-title-format frame-title-format)

;; TUI prettification
(unless (display-graphic-p)
  (when (version<= "31" emacs-version)
    (standard-display-unicode-special-glyphs)
    (set-display-table-slot standard-display-table 5 ?│)  ;; ?┃ ?┆ ?┇
    (set-display-table-slot standard-display-table 'truncation
                            (make-glyph-code ?… 'shadow))
    (set-display-table-slot standard-display-table 'wrap
                            (make-glyph-code ?↩ 'shadow))
    ;; `...' of outline/hideshow folds, matching `org-ellipsis'
    (set-display-table-slot standard-display-table 'selective-display
                            (vconcat (mapcar (lambda (c) (make-glyph-code c 'shadow))
                                             " ⋯")))
    ;; Dim the \ of octal escapes and the ^ of control chars
    (set-display-table-slot standard-display-table 'escape
                            (make-glyph-code ?\\ 'shadow))
    (set-display-table-slot standard-display-table 'control
                            (make-glyph-code ?^ 'shadow))
    ;; Child frame borders (corfu, tty-tip, posframe): rounded, thin,
    ;; and dimmed like window separators
    (pcase-dolist (`(,slot . ,char) '((box-vertical   . ?│)
                                      (box-horizontal . ?─)
                                      (box-down-right . ?╭)
                                      (box-down-left  . ?╮)
                                      (box-up-right   . ?╰)
                                      (box-up-left    . ?╯)))
      (set-display-table-slot standard-display-table slot
                              (make-glyph-code char 'vertical-border))))
  (setq-default display-fill-column-indicator-character ?┊)
  ;; Emacs 31+: sync cursor shape/color with `cursor-type' and the
  ;; `cursor' face, and set the terminal title from `frame-title-format'.
  ;; Read at terminal init, so they must be set before any tty frame.
  (setopt ; xterm-update-cursor t ; seems to slow down cursor movement
          xterm-set-window-title t))

(defun +tui-unset-background ()
  "Remove the background color from the default face in TUI."
  (interactive)
  (unless (display-graphic-p)
    (set-face-attribute 'default nil :background "unspecified-bg")))

(add-hook 'server-after-make-frame-hook #'+tui-unset-background)

(when (fboundp 'tty-tip-mode)
  (tty-tip-mode +1))

;; A quick way to toggle maximized
(global-set-key (kbd "C-M-<return>") #'toggle-frame-fullscreen)

;; Enable smooth scroll when it's available
(when (fboundp 'pixel-scroll-precision-mode)
  (pixel-scroll-precision-mode t))

;; NOTE: {initial,default}-buffer-alist is moved to early-init.el

;; Mac-specific settings
(when k|mac
  (use-package ns-auto-titlebar
    :init
    (ns-auto-titlebar-mode)))

;; Mode line
(set-face-attribute 'mode-line nil :box nil :underline nil :overline nil)
(set-face-attribute 'mode-line-inactive nil :box nil :underline nil :overline nil)
(set-face-attribute 'mode-line-active nil :box nil :underline nil :overline nil)

;; I'm the winner ;-)
(use-package winner
  :disabled                             ; Disabled due to clear evidence that this contributes to 10% latency
  :ensure nil
  :defer t
  :bind (:map winner-mode-map
              ("C-x C-," . winner-undo)
              ("C-x C-." . winner-redo))
  :init
  (defvar winner-dont-bind-my-keys t)
  (add-hook 'after-init-hook #'winner-mode))

(use-package winum
  ;; M-0 is reserved for Treemacs
  ;; Treemacs will be moved here from apps soon
  :hook ((after-init . winum-mode))
  :init
  (setq winum-auto-setup-mode-line nil) ; prelude-modeline shows the number
  :bind (("M-1" . winum-select-window-1)
         ("M-2" . winum-select-window-2)
         ("M-3" . winum-select-window-3)
         ("M-4" . winum-select-window-4)
         ("M-5" . winum-select-window-5)
         ("M-6" . winum-select-window-6)
         ("M-7" . winum-select-window-7)
         ("M-8" . winum-select-window-8)
         ("M-9" . winum-select-window-9)))

;; Eye candy icons
(use-package nerd-icons :demand t)

;; Rainbow
(use-package rainbow-mode
  :commands (rainbow-mode))

;; Enable ligatures
(when (fboundp 'mac-auto-operator-composition-mode)
  (mac-auto-operator-composition-mode))

;; valign
(use-package valign
  :commands (valign-mode))

;; ligatures
(use-package ligature
  :config
  (ligature-set-ligatures 'prog-mode '("|||>" "<|||" "<==>" "<!--" "####" "~~>" "***" "||=" "||>"
                                       ":::" "::=" "=:=" "===" "==>" "=!=" "=>>" "=<<" "=/=" "!=="
                                       "!!." ">=>" ">>=" ">>>" ">>-" ">->" "->>" "-->" "---" "-<<"
                                       "<~~" "<~>" "<*>" "<||" "<|>" "<$>" "<==" "<=>" "<=<" "<->"
                                       "<--" "<-<" "<<=" "<<-" "<<<" "<+>" "</>" "###" "#_(" "..<"
                                       "..." "+++" "/==" "///" "_|_" "www" "&&" "^=" "~~" "~@" "~="
                                       "~>" "~-" "**" "*>" "*/" "||" "|}" "|]" "|=" "|>" "|-" "{|"
                                       "[|" "]#" "::" ":=" ":>" ":<" "$>" "==" "=>" "!=" "!!" ">:"
                                       ">=" ">>" ">-" "-~" "-|" "->" "--" "-<" "<~" "<*" "<|" "<:"
                                       "<$" "<=" "<>" "<-" "<<" "<+" "</" "#{" "#[" "#:" "#=" "#!"
                                       "##" "#(" "#?" "#_" "%%" ".=" ".-" ".." ".?" "+>" "++" "?:"
                                       "?=" "?." "??" ";;" "/*" "/=" "/>" "//" "__" "~~" "(*" "*)"
                                       "\\\\" "://" "/\\" "\\/"))
  (ligature-set-ligatures 'markdown-mode '("[ ]" "[X]"))
  (global-ligature-mode t))

;; let left and right side windows occupy full frame height
(setopt window-sides-vertical t)

;; fix bad default behavior
;; ... but some packages (e.g. checkdoc) rely on the default behavior.
;; (setopt display-buffer-base-action
;;         '((display-buffer-reuse-window display-buffer-same-window)
;;           (reusable-frames . t)))
(setopt even-window-sizes nil)
(setq window-combination-limit 'display-buffer)
(setq window-combination-resize t)

;; Helper function for display-buffer-alist.
(defun +has-mode (major-modes)
  (lambda (buffer-name action)
    (with-current-buffer buffer-name (apply #'derived-mode-p major-modes))))

;; I hate emacs layout venomously!
;; Let's fix it once and for all.
;; FIXME: This still does not do what I want.
;; I want a "side" to be a list of buffers associated with this "side".
;; And I can hide or show them at once.
;; The "side window" however is still disconnected with the buffers.
;; (setopt display-buffer-alist
;;  `(;; Side windows: bottom
;;    ("^magit: "
;;     (display-buffer-reuse-window
;;      display-buffer-in-side-window)
;;     (side . bottom)
;;     (slot . 0)
;;     (window-height . 0.4)
;;     (dedicated . t))
;;    ("^\\*.*-?compilation\\*"
;;     (display-buffer-reuse-window
;;      display-buffer-pop-up-window
;;      display-buffer-in-side-window)
;;     (side . bottom)
;;     (window-height . 0.3)
;;     (slot . 1)
;;     (dedicated . t))
;;    ("^\\*Backtrace\\*\\'"
;;     (display-buffer-reuse-window
;;      display-buffer-in-side-window)
;;     (side . bottom)
;;     (window-height . 0.3)
;;     (slot . 2)
;;     (dedicated . t))
;;    ("\\*quickrun\\*"
;;     (display-buffer-reuse-window
;;      display-buffer-in-side-window)
;;     (side . bottom)
;;     (slot . 3)
;;     (dedicated . t))
;;    (,(+has-mode '(haskell-interactive-mode))
;;     (display-buffer-reuse-mode-window
;;      display-buffer-in-side-window)
;;     (side . bottom)
;;     (window-height . 0.4)
;;     (slot . 4)
;;     (dedicated . t))
;;    (,(+has-mode '(inferior-python-mode))
;;     (display-buffer-reuse-mode-window
;;      display-buffer-in-side-window)
;;     (window-height . 0.4)
;;     (side . bottom)
;;     (slot . 5)
;;     (dedicated . t))
;;    ("^\\*\\(.*-\\)?e?shell\\*"
;;     (display-buffer-reuse-mode-window
;;      display-buffer-in-side-window)
;;     (side . bottom)
;;     (slot . 6)
;;     (window-height . 0.4)
;;     (dedicated . t))
;;    ("-eat\\*\\'"
;;     (display-buffer-reuse-mode-window
;;      display-buffer-in-side-window)
;;     (window-height . 0.4)
;;     (mode vterm-mode vterm-copy-mode)
;;     (side . bottom)
;;     (slot . 7)
;;     (dedicated . t))
;;    ("vterm*"
;;     (display-buffer-reuse-mode-window
;;      display-buffer-in-side-window)
;;     (window-height . 0.4)
;;     (mode vterm-mode vterm-copy-mode)
;;     (side . bottom)
;;     (slot . 7)
;;     (dedicated . t))
;;    ("^\\*ielm\\*"
;;     (display-buffer-reuse-mode-window
;;      display-buffer-in-side-window)
;;     (side . bottom)
;;     (window-height . 0.4)
;;     (slot . 8)
;;     (dedicated . t))
;;    (,(+has-mode '(comint-mode))
;;     (display-buffer-reuse-mode-window
;;      display-buffer-in-side-window)
;;     (side . bottom)
;;     (window-height . 0.4)
;;     (slot . 9)
;;     (dedicated . t))
;;    ("^\\*[Ff]ly"
;;     (display-buffer-reuse-mode-window
;;      display-buffer-in-side-window)
;;     (side . bottom)
;;     (window-height . 0.4)
;;     (slot . 10)
;;     (dedicated . t))

;;    ;; Side windows: right
;;    ("^\\*[Hh]elp.*"
;;     (display-buffer-reuse-mode-window
;;      display-buffer-in-side-window)
;;     (side . right)
;;     (window-width . 80)
;;     (slot . 0)
;;     (dedicated . t)
;;     (inhibit-same-window . t))

;;    ;; Temporary buffers that contain rich contents
;;    ("^\\*ripgrep-search\\*"
;;     (display-buffer-reuse-window
;;      display-buffer-reuse-mode-window
;;      display-buffer-at-bottom))
;;    ("^\\*grep\\*"
;;     (display-buffer-reuse-window
;;      display-buffer-reuse-mode-window
;;      display-buffer-at-bottom))
;;    ("^\\*vc-diff\\*\\'"
;;     (display-buffer-reuse-window
;;      display-buffer-reuse-mode-window
;;      display-buffer-in-direction)
;;     (direction . right))
;;    ("^\\*Warnings"
;;     (display-buffer-reuse-window
;;      display-buffer-at-bottom))

;;    ;; Telega
;;    (,(+has-mode '(telega-root-mode))
;;     (display-buffer-in-side-window)
;;     (window-width . 0.35)
;;     (side . right)
;;     (slot . 0)
;;     (dedicated . t))
;;    (,(+has-mode '(telega-chat-mode))
;;     (display-buffer-reuse-mode-window
;;      display-buffer-at-bottom)
;;     (mode . telega-chat-mode)
;;     (dedicated . t))

;;    ;; Fix magit commit: show the two buffers simultaneously.
;;    ("COMMIT_MSG"
;;     (display-buffer-in-side-window)
;;     (side . bottom)
;;     (dedicated . t)
;;     (slot . 0))
;;    ("^magit-diff"
;;     (display-buffer-in-side-window)
;;     (side . bottom)
;;     (dedicated . t)
;;     (slot . 1))
;;    ))

;; FIXME: window-toggle-side-windows unfortunately relies on the
;; existence of side windows to decide whether to show or to hide side
;; windows.  It cannot toggle only one side.  Treemacs is a victim.
;; (global-set-key [C-tab] #'window-toggle-side-windows)

;; Minimap
(use-package minimap
  :commands (minimap-mode)
  :config
  (setq minimap-window-location 'right))

;; Enable context menu
(context-menu-mode +1)
(setq-default context-menu-functions
              '(context-menu-ffap
                k|context-menu-hideshow
                occur-context-menu
                context-menu-region
                context-menu-undo))

(defun k|context-menu-hideshow (menu click)
  "Populate MENU with `hideshow' commands."
  (unwind-protect
      (save-excursion
        (mouse-set-point click)
        (if (hs-already-hidden-p)
            (define-key-after menu [hs-show-block]
              '(menu-item "Show block"
                          (lambda (click) (interactive "e")
                            (save-excursion
                              (mouse-set-point click)
                              (hs-show-block)))))
          (define-key-after menu [hs-hide-block]
            '(menu-item "Hide block"
                        (lambda (click) (interactive "e")
                          (save-excursion
                            (mouse-set-point click)
                            (hs-hide-block)))))))
    nil)
  (define-key-after menu [hs-separator]
    menu-bar-separator)
  menu)

;; Hideshow
(add-hook 'prog-mode-hook #'hs-minor-mode)
(defun +hs-set-up-overlay (overlay)
  "Show how many lines the folded OVERLAY hides."
  (let ((lines (1- (count-lines (overlay-start overlay) (overlay-end overlay)))))
    (overlay-put overlay 'display
                 (propertize (cond ((> lines 1) (format " ⋯ %d lines" lines))
                                   ((= lines 1) " ⋯ 1 line")
                                   (t " ⋯"))
                             'face 'shadow
                             'mouse-face 'highlight
                             'help-echo "mouse-1: show hidden lines"
                             'keymap '(keymap (mouse-1 . hs-toggle-hiding))))))
(setq hs-set-up-overlay #'+hs-set-up-overlay)
(with-eval-after-load 'hideshow
  (diminish 'hs-minor-mode ""))

;; Provide mixed-pitch faces
(use-package mixed-pitch
  :disabled
  :hook
  (org-mode . mixed-pitch-mode)
  (markdown-mode . mixed-pitch-mode)
  ;; We can't simply use text-mode here: Magit COMMIT_MSG is also
  ;; text-mode.
  :config
  (dolist (i '(org-drawer org-special-keyword org-property-value))
    (push i mixed-pitch-fixed-pitch-faces)))

;; I don't really like which-key, but it's helpful when it's
;; helpful...  *wink*
(use-package which-key
  :diminish ""
  :hook (after-init . which-key-mode))

;; Install some theme packs.
(use-package doom-themes :defer t)
(use-package modus-themes :defer t)
(use-package ef-themes :defer t)

(setopt modus-themes-italic-constructs nil
        modus-themes-bold-constructs t
        modus-themes-faces t
        modus-themes-variable-pitch-ui t
        modus-themes-disable-other-themes t)

;; Auto switch dark and light.
;; (add-hook 'ns-system-appearance-change-functions #'prelude-switch-light-dark)

;; FIXME: Side windows?
(defun window-lift ()
  "Lift the selected window to replace its parent in the window tree."
  (interactive)
  (let ((sibling (or (window-prev-sibling)
                     (window-next-sibling)))
        (keymap (let ((keymap (make-sparse-keymap)))
                  (define-key keymap (kbd "l") #'window-lift)
                  keymap)))
    ;; In the following configuration
    ;;
    ;; |-----|-----|
    ;; | W1  |     |
    ;; |-----| W3  |
    ;; | W2  |     |
    ;; |-----|-----|
    ;;
    ;; If W3 is selected, it's prev-sibling won't be a leaf.
    (when (and sibling
               (not (and (window-buffer sibling)
                         (minibufferp (window-buffer sibling)))))
      (set-transient-map keymap t nil nil 0.5)
      (delete-window sibling))))

(global-set-key (kbd "C-x l") #'window-lift)

;; Make side windows `C-x 1'-able
(advice-add 'delete-other-windows :before
            (lambda (&rest args)
              (let ((w (selected-window)))
                (when (window-parameter w 'window-side)
                  (set-window-parameter w 'window-side nil)
                  (set-window-parameter w 'window-slot nil)))))

(use-package dashboard
  :commands (dashboard-refresh-buffer)
  :config
  (setq dashboard-items '((recents . 5)
                          (projects . 5)))
  (setq dashboard-center-content t)
  (setq dashboard-banner-logo-title "Happy Hacking!"))

;; Tabs are padded blocks: the number, the icon of the buffer and its
;; name, and a dot when the file is modified.  The current one is marked
;; by a bar, and has its number in the accent color and its icon in
;; color.  No buttons, as
;; tabs are driven from the keyboard.
(defface +tab-bar-tab-number '((t :inherit shadow :weight normal))
  "Face for the number of a tab."
  :group 'tab-bar-faces)

(defface +tab-bar-tab-marker '((t :inherit tab-bar-tab-group-current))
  "Face for the bar before the current tab."
  :group 'tab-bar-faces)

(defface +tab-bar-tab-number-current '((t :inherit tab-bar-tab-group-current))
  "Face for the number of the current tab."
  :group 'tab-bar-faces)

(defface +tab-bar-tab-modified '((t :inherit warning :weight normal))
  "Face for the dot of a tab whose file is modified."
  :group 'tab-bar-faces)

(defun +tab-bar--buffer (tab)
  "Return the buffer TAB is named after, or nil."
  (unless (alist-get 'explicit-name tab)
    (get-buffer (alist-get 'name tab))))

(defun +tab-bar-tab-name-format-block (name tab i)
  "Make NAME of TAB, number I, a block with its number, icon and state."
  (let* ((current (eq (car tab) 'current-tab))
         (buffer (+tab-bar--buffer tab))
         (icon (and buffer
                    (require 'nerd-icons nil t)
                    (with-current-buffer buffer (nerd-icons-icon-for-buffer)))))
    (concat (if current (propertize "▎" 'face '+tab-bar-tab-marker) " ")
            (propertize (format "%d " i)
                        'face (if current '+tab-bar-tab-number-current '+tab-bar-tab-number))
            (cond ((not icon) "")
                  ;; Its color is kept, but not its font or raise.
                  (current (propertize (concat icon " ") 'display nil))
                  (t (concat (substring-no-properties icon) " ")))
            name
            (if (and buffer (buffer-file-name buffer) (buffer-modified-p buffer))
                (propertize " ●" 'face '+tab-bar-tab-modified)
              "")
            " ")))

(use-package tab-bar
  :ensure nil
  :bind (("C-<tab>" . tab-next)
         ("C-S-<tab>". tab-previous))
  :custom
  (tab-bar-history-mode t)
  (tab-bar-format '(tab-bar-format-tabs tab-bar-separator))
  (tab-bar-separator " ")
  (tab-bar-close-button-show nil)
  (tab-bar-auto-width nil)
  (tab-bar-tab-name-truncated-max 24)
  (tab-bar-tab-name-format-functions
   '(tab-bar-tab-name-format-truncated
     +tab-bar-tab-name-format-block
     tab-bar-tab-name-format-face
     tab-bar-tab-name-format-mouse-face)))

(use-package tab-bar
  :disabled
  :ensure nil
  :demand t
  :custom
  (tab-bar-mode t)
  (tab-bar-history-mode t)
  :config
  (setq tab-bar-new-tab-choice #'dashboard-refresh-buffer)

  ;; Make tab-bar--load-buttons do nothing to prevent it from
  ;; overriding our pretty icons.
  (advice-add 'tab-bar--load-buttons :override (lambda (&rest _args)))

  ;; ;; the low-res icons are soooo ugly!!
  ;; ;; the proper way to do this is perhaps defining tab-bar-* icons before loading tab-bar
  ;; ;; but all-the-icons has another definition for 'define-icon'.
  ;; ;; so let's do it this way until all-the-icons remove that definition.
  ;; (setq tab-bar-new-button (nerd-icons-faicon "add")
  ;;       tab-bar-back-button (nerd-icons-faicon "chevron-left")
  ;;       tab-bar-forward-button (all-the-icons-faicon "chevron-right"))

  ;; we can't use all-the-icons for the close button because its face
  ;; gets overwritten by tab-bar's format function.
  (setq tab-bar-close-button-show t)
  (setq tab-bar-close-button (propertize " ⨉" 'close-tab t))
  (setq tab-bar-format '(tab-bar-format-history tab-bar-format-tabs tab-bar-separator tab-bar-format-add-tab)))

(use-package hl-line
  :hook (( prog-mode yaml-ts-mode yaml-mode
           TeX-mode LaTeX-mode)
         . hl-line-mode))

(use-package solaire-mode
  :disabled
  :hook (after-init . solaire-global-mode))


;; line numbers
(add-hook 'prog-mode-hook #'display-line-numbers-mode)
(add-hook 'text-mode-hook #'display-line-numbers-mode)
(setq-default display-line-numbers-grow-only t
              display-line-numbers-width 4
              line-number-extra-spaces 2  ; This depends on one of my custom patches
              )


;; toggle mwheel horizontal scroll when toggling truncate-lines
(advice-add 'toggle-truncate-lines :after '+enable-horizontal-scroll)
(defun +enable-horizontal-scroll (&rest _)
  (if truncate-lines
      (progn (setq mouse-wheel-tilt-scroll t)
             (setq mouse-wheel-flip-direction t))
    (setq mouse-wheel-tilt-scroll nil)))


(use-package page-break-lines
  :disabled
  :hook (prog-mode . page-break-lines-mode))


(defun set-frame-alpha (alpha)
  (interactive "sAlpha: ")
  (set-frame-parameter nil 'alpha (string-to-number alpha)))

(defun toggle-frame-decorated ()
  (interactive)
  (let ((v (frame-parameter nil 'undecorated)))
    (set-frame-parameter nil 'undecorated (not v))))


(use-package rotate
  :defer t)


;; Allow setting preferred terminal emulator.
;; Think 'pterm' as (1) preferred term, (2) prelude-term, or (3) parametric term.
(defcustom prelude-term 'vterm
  "Preferred terminal emulator. Used by project."
  :group 'prelude
  :type 'symbol)

(defun pterm (&rest args)
  (interactive)
  (cond ((eq prelude-term 'eat)
         (funcall 'eat nil args))
        (t
         (funcall 'vterm args))))

(defun pterm-other-window (&rest args)
  (interactive)
  (cond ((eq prelude-term 'eat)
         (funcall 'eat-other-window nil args))
        (t
         (funcall 'vterm-other-window args))))

(defun pterm-run-in-current-buffer ()
  (interactive)
  (cond ((eq prelude-term 'eat)
         (progn
           (unless (derived-mode-p 'eat-mode)
             (let ((program (or explicit-shell-file-name
                              (getenv "ESHELL")
                              shell-file-name)))
               (eat-mode)
               (eat-exec (current-buffer) (buffer-name) "/usr/bin/env" nil
                         (list "sh" "-c" program))))))
        (t
         (unless (derived-mode-p 'vterm-mode)
           (vterm-mode)))))

;; Dropdown terminal
(defun drop-down-term ()
  "Open a drop-down terminal in the same directory as the current file."
  (interactive)
  (use-package vterm :ensure t)
  (let ((buffer (get-buffer-create "*dd-term*"))
        win)
    (with-current-buffer buffer
      (pterm-run-in-current-buffer))
    (setq win
          (display-buffer-in-side-window
           buffer
           '((side . top)
             (dedicated . t))))
    (select-window win)))

(defalias 'dd-term 'drop-down-term)
(defalias 'ddt 'drop-down-term)

;; nyanmacs
(use-package nyan-mode
  ;; enable it manually when feeling good
  )

(provide 'prelude-ui)
