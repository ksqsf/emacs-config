;;; preloude-prog ---  -*- lexical-binding: t; -*-

;;; Commentary:

;;; Configuration for programming needs.
;;; Some portions might be a standalone module.

;;; Code:

;; show paren mode
(show-paren-mode t)
(setq show-paren-delay 0.0)

;; tab behavior
(setq-default indent-tabs-mode nil)
(setq tab-always-indent 'complete)

;; xref
(setq xref-history-storage 'xref-window-local-history)
(setq xref-search-program 'ripgrep)
(when (fboundp 'global-xref-mouse-mode)
  (global-xref-mouse-mode t))

;; re-builder syntax
(setq reb-re-syntax 'string)

;; imenu
(setq imenu-auto-rescan t)

;; compilation
(setq compilation-scroll-output 'first-error)

;; Prettify compilation and grep buffers: the colors that programs print,
;; messages without underlines, the current one highlighted, grep
;; results under the names of their files, and the header dimmed.
(setq compilation-message-face 'default
      next-error-message-highlight t
      grep-use-headings t
      xref-file-name-display 'project-relative)
(add-hook 'compilation-filter-hook #'ansi-color-compilation-filter)
(with-eval-after-load 'compile
  (font-lock-add-keywords
   'compilation-mode
   '(("^-\\*- mode: compilation;.*-\\*-$" 0 'shadow t)
     ("^Compilation started at .*$" 0 'shadow t))))
(with-eval-after-load 'grep
  (font-lock-add-keywords
   'grep-mode
   '(("^-\\*- mode: grep;.*-\\*-$" 0 'shadow t)
     ("^Grep started at .*$" 0 'shadow t))))

;; common prog-mode behaviors
(add-hook 'prog-mode-hook #'visual-wrap-prefix-mode)
;; (add-hook 'prog-mode-hook #'flymake-mode) ; noise!
(add-hook 'prog-mode-hook #'flyspell-prog-mode)
(add-hook 'prog-mode-hook 'goto-address-prog-mode)
;;(etags-regen-mode t)

;; Automatically make the current file executable if it has a shebang.
(add-hook 'after-save-hook
          #'executable-make-buffer-file-executable-if-script-p)


;;; Tree-sitter basic configuration
(setq treesit-enabled-modes t)
(when (boundp 'treesit-extra-load-path)
  (add-to-list 'treesit-extra-load-path (no-littering-expand-var-file-name "tree-sitter")))
(setq major-mode-remap-alist
      '((rust-mode . rust-ts-mode)))

(with-eval-after-load 'treesit
  (defun treesit--explorer-jump-advice-really-jump (button)
    "Really jump to the node, not just highlight it."
    (with-current-buffer treesit--explorer-source-buffer
      (goto-char (button-get button 'node-start))))
  (advice-add 'treesit--explorer-jump :after #'treesit--explorer-jump-advice-really-jump))


;;; Indentation bars

(use-package indent-bars
  ;; indent-bars-mode must be run after the indentation settings are done.
  ;; we put it before any other settings, so the hook gets run last.
  :config
  (setq indent-bars-no-descend-lists t)
  (setq indent-bars-display-on-blank-lines 'least)
  (setq indent-bars-treesit-support t)
  (setq indent-bars-no-descend-lists 'skip)
  :hook (((lua-mode c-mode c++-mode java-mode yaml-mode yaml-ts-mode) . indent-bars-mode)))


;;; Snippets
(use-package yasnippet
  :commands (yas-minor-mode yas-global-mode))

(use-package yasnippet-snippets
  :after (yasnippet)
  :defer 10
  :config
  (yasnippet-snippets-initialize))

(use-package hl-todo
  :hook (prog-mode . hl-todo-mode))

(use-package rainbow-delimiters
  :hook (c-common-mode . rainbow-delimiters-mode))

(use-package puni
  :disabled
  :hook (prog-mode . puni-mode))


;;; Language Server Protocol
(setq read-process-output-max (* 1024 1024))

(use-package eglot
  :commands (eglot eglot-ensure)
  :config
  (setq eglot-autoreconnect 60
        eglot-autoshutdown t
        eglot-events-buffer-config '(:size 0 :format full)))

(use-package eglot-x
  :after eglot
  :vc (:fetcher github :repo "nemethf/eglot-x")
  :config
  (eglot-x-setup))

;;
;; lsp-mode is powerful and cool!  but it has severe performance
;; problems. not lsp-mode but emacs itself is to blame.
;;
(use-package lsp-mode
  :commands (lsp lsp-mode)
  :config
  (setq lsp-headerline-breadcrumb-enable nil
        lsp-enable-snippet t)

  ;; LSP lens performs poorly on older Emacs versions.
  ;; Emacs 29 introduced noverlay -- which make overlays exponentially faster.
  (setq lsp-lens-enable (not (version< emacs-version "29")))

  ;; *DANGER*: It warns that you shouldn't use this unless you know
  ;; the internals of lsp-mode.
  ;; その時はその時だ
  (setq lsp-auto-guess-root t))

(use-package lsp-ui
  :after (lsp-mode)
  :commands (lsp-ui-mode))

(defcustom prelude-auto-lsp nil
  "Whether to start lsp automatically on all supported languages."
  :group 'prelude
  :type 'boolean)

(defcustom prelude-lsp-client 'eglot
  "The LSP client to use.

One of `lsp-mode', `eglot', or `lsp-bridge'."
  :group 'prelude
  :type 'symbol)

(defun k|lsp-ensure ()
  "Ensure the preferred lsp client has started."
  (interactive)
  (catch 'foo
    (cond ((not prelude-auto-lsp)
           (throw 'foo nil))
          ((eq prelude-lsp-client 'lsp-bridge)
           (lsp-bridge-mode)
           ;; Let lsp-bridge control when popups should be displayed.
           (setq-local corfu-auto nil))
          ((eq prelude-lsp-client 'lsp-mode)
           (lsp-deferred))
          ((eq prelude-lsp-client 'eglot)
           (eglot-ensure)))))


(use-package dap-mode
  :disabled
  :commands (dap-mode)
  :config
  (require 'dap-lldb))

(use-package dape
  :defer t
  :bind-keymap ("C-x C-a" . dape-global-map))


(use-package dumb-jump
  :commands (dumb-jump-xref-activate)
  :init
  (add-hook 'xref-backend-functions #'dumb-jump-xref-activate))


;;; GDB
;; Refer to https://debbugs.gnu.org/cgi/bugreport.cgi?bug=33548
(setq gdb-mi-decode-strings 'utf-8)


(use-package copilot
  :ensure t
  ;; :hook (prog-mode . copilot-mode)
  :bind (:map copilot-completion-map
              ("<tab>" . copilot-accept-completion)
              ("TAB" . copilot-accept-completion)
              ("C-<tab>" . copilot-accept-completion-by-word)
              ("C-TAB" . copilot-accept-completion-by-word)
              ("C-n" . copilot-next-completion)
              ("C-p" . copilot-previous-completion)))


(use-package citre
  :hook (c-mode-common . citre-mode)
  :hook (c-ts-mode . citre-mode)
  :hook (c++-ts-mode . citre-mode)
  :hook (swift-mode . citre-mode))


(use-package quickrun
  :defer t)


(defun comint-use-persistent-input-history (filename)
  "Enable persistent input history in a Comint buffer.
The history is stored in FILENAME."
  (setq comint-input-ring-file-name filename)
  (comint-read-input-ring t))


(use-package symbol-overlay
  :diminish ""
  :hook (prog-mode . symbol-overlay-mode)
  :bind ("C-c i" . symbol-overlay-put))


;; show git diff info in fringe
(use-package diff-hl
  :hook (prog-mode . diff-hl-mode)
  ;; diff-hl-dired-mode is buggy.
  ;; :hook (dired-mode . diff-hl-dired-mode)
  :config
  ;; Thin bars in the margin.
  (setq diff-hl-margin-symbols-alist
        '((insert . "▎") (delete . "▎") (change . "▎")
          (unknown . "?") (ignored . "i") (reference . " ")))
  (with-eval-after-load 'diff-hl-margin
    (pcase-dolist (`(,face . ,color) '((diff-hl-margin-insert . success)
                                       (diff-hl-margin-delete . error)
                                       (diff-hl-margin-change . font-lock-function-name-face)))
      (set-face-attribute face nil :foreground 'unspecified :background 'unspecified
                          :inherit color)))
  (diff-hl-margin-mode)
  (add-hook 'magit-pre-refresh-hook 'diff-hl-magit-pre-refresh)
  (add-hook 'magit-post-refresh-hook 'diff-hl-magit-post-refresh)
  (setq diff-hl-disable-on-remote t))


;; structural navigation and editing
;; depends on emacs 29 treesit.el
(use-package combobulate
  :defer t
  :vc (:fetcher github :repo "mickeynp/combobulate")
  :hook ((python-ts-mode . combobulate-mode)
         (js-ts-mode . combobulate-mode)
         (css-ts-mode . combobulate-mode)
         (yaml-ts-mode . combobulate-mode)
         (typescript-ts-mode . combobulate-mode)
         (tsx-ts-mode . combobulate-mode))
  :bind (:map combobulate-key-map
              (("C-M-U" . combobulate-mark-node-dwim)
               ("M-h" . nil))))


(use-package devdocs
  :commands (devdocs-install devdocs-update-all devdocs-search))


(use-package realgud
  :defer t)


(with-eval-after-load 'ebrowse
  (keymap-unset ebrowse-tree-mode-map "C-l"))


(use-package rmsbolt
  :defer t)

(defun godbolt ()
  "Send the current buffer to Compiler Explorer."
  (interactive)
  (let ((url (goldbolt--construct-url)))
    (browse-url (format "https://godbolt.org/%s" ()))))


(use-package editorconfig
  :ensure nil
  :config
  (editorconfig-mode t))


(use-package eldoc-cmake
  :hook (cmake-ts-mode-hook . eldoc-cmake-enable))


(use-package flymake
  :ensure nil
  :config
  (when (version< emacs-version "32")
    (setopt flymake-show-diagnostics-at-end-of-line 'short))
  ;; As in the mode line.
  (setopt flymake-margin-indicators-string
          '((error "✖" compilation-error)
            (warning "▲" compilation-warning)
            (note "•" compilation-info)))
  (setopt flymake-inline-diagnostics
          '((current-line . fancy)
            (t . short))))


(provide 'prelude-prog)
;;; prelude-prog.el ends here
