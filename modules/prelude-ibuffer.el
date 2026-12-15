;;; -*- lexical-binding: t; -*-
;; ibuffer is chosen in favor of list-buffers in core.el

(use-package ibuffer
  :ensure nil
  :commands (ibuffer ibuffer-switch-to-saved-filter-groups)
  :hook (ibuffer-mode . (lambda () (ibuffer-switch-to-saved-filter-groups "Normal")))
  :hook (ibuffer-mode . nerd-icons-ibuffer-mode)
  :config
  (setq ibuffer-saved-filter-groups
        '(("Normal"
           ("Dired" (mode . dired-mode))
           ("Emacs" (or
                     (name . "^\\*scratch\\*$")
                     (name . "^\\*Messages\\*$")
                     (name . "^\\*compilation\\*")
                     (name . "^\\*dashboard\\*$")
                     (name . "^\\*Backtrace\\*$")
                     (name . "^\\*Packages\\*$")))
           ("Text" (or
                    (mode . org-mode)
                    (mode . markdown-mode)
                    (mode . markdown-ts-mode)
                    (mode . text-mode)))
           ("Tex" (mode . tex-mode))
           ("Code" (or
                    (mode . emacs-lisp-mode)
                    (mode . haskell-mode)
                    (mode . rust-mode)
                    (mode . rustic-mode)
                    (mode . html-mode)
                    (mode . css-mode)
                    (mode . python-mode)
                    (mode . prog-mode)))
           ("Magit" (name . "^magit"))
           ("Help" (or
                    (name . "^\\*Help\\*$")
                    (name . "^\\*info\\*$")
                    (name . "^\\*Apropos\\*$")))
           ("Custom" (or
                      (mode . customi-mode)
                      (name . "^\\*Customize")))
           ("IRC" (or
                   (mode . erc-mode)))
           ("Telega" (or
                      (mode . telega-root-mode)
                      (mode . telega-chat-mode))))))
  (setq ibuffer-show-empty-filter-groups nil
        ibuffer-default-sorting-mode 'filename/process)

  (use-package nerd-icons-ibuffer
    :commands (nerd-icons-ibuffer-mode)))

;; Appearance, like `lifestream'
(defun +ibuffer-prettify-group (insert name display-name filter-string format buffers)
  "Call INSERT, and show the group as a plain heading with a count.
The \"[ \" and \" ]\" around the name are replaced in the text itself,
not hidden, so that point never lands on invisible text.
The other arguments are those of `ibuffer-insert-filter-group'."
  (let ((start (point)))
    (funcall insert name display-name filter-string format buffers)
    (save-excursion
      (goto-char start)
      (delete-char 2)                   ; "[ "
      (goto-char (pos-eol))
      (let ((props (text-properties-at (1- (point)))))
        (delete-char -2)                ; " ]"
        (insert (apply #'propertize (format "  %d" (length buffers))
                       (plist-put (copy-sequence props) 'font-lock-face 'shadow))))
      ;; An empty line above, which commands do not see.
      (let ((overlay (make-overlay start (pos-eol))))
        (overlay-put overlay 'evaporate t)
        (overlay-put overlay 'before-string "\n")))))

(with-eval-after-load 'ibuffer
  (advice-add 'ibuffer-insert-filter-group :around #'+ibuffer-prettify-group)
  (set-face-attribute 'ibuffer-filter-group-name nil
                      :inherit '(bold font-lock-keyword-face))
  (set-face-attribute 'ibuffer-title nil :inherit 'shadow))

(with-eval-after-load 'nerd-icons-ibuffer
  (dolist (face '(nerd-icons-ibuffer-dir-face nerd-icons-ibuffer-size-face
                  nerd-icons-ibuffer-mode-face nerd-icons-ibuffer-file-face))
    (set-face-attribute face nil :inherit 'shadow))
  (setq nerd-icons-ibuffer-formats
        '((mark modified read-only locked " " (icon 2 2)
                (name 36 36 :left :elide) "  " (mode+ 16 16 :left :elide)
                " " (size-h 8 -1 :right) "  " filename-and-process+)
          (mark " " (name 16 -1) " " filename))))

(use-package ibuffer-project
  :disabled  ;; Not very useful
  :after (ibuffer)
  :custom
  (ibuffer-project-use-cache t)
  :hook (ibuffer . (lambda ()
                     (setq ibuffer-filter-groups (ibuffer-project-generate-filter-groups)))))

(provide 'prelude-ibuffer)
