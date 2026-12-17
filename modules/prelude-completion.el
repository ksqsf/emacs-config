;;; -*- lexical-binding: t; -*-

(savehist-mode +1)

(use-package completion
  :ensure nil
  :custom
  (completion-styles '(orderless))      ; Later `+fuzzy', see below.
  (completions-detailed t)
  (minibuffer-visible-completions t)
  (completions-group t)
  (completion-auto-select 'second-tab)
  (completion-eager-update t)
  ;; (global-completion-preview-mode t)
  )

(use-package orderless
  :demand t
  :custom
  (orderless-matching-styles
   '(orderless-prefixes                 ; Match a component as multiple word prefixes.
     orderless-initialism               ; Match a component as an initialism.
     orderless-regexp))                 ; Match a component as a regexp.
  (orderless-smart-case t))

;; Fuzzy matching, everywhere.  Orderless finds the candidates: words can be
;; in any order, and `!' and so on work as usual, but words can also leave
;; out letters.  Then the best matches come first: those at the starts of
;; words, like gp for ghostel-project, and then the others, scored by Emacs
;; as for its style `flex'.  In file names, matches in the last part win.
(require 'cl-lib)
(defvar orderless-matching-styles)
(defvar orderless-component-separator)
(defvar vertico-sort-function)

(defun +fuzzy-starts-regexp (word)
  "Return a regexp for WORD, typed as the starts of words.
Each letter follows the one before it, or starts another word."
  (let ((first t))
    (mapconcat (lambda (char)
                 (let ((letter (format "\\(%s\\)" (regexp-quote (string char)))))
                   (prog1 (cond ((not first)
                                 (concat "\\(?:.*?[^[:alnum:]]\\)??" letter))
                                ((string-match-p "[[:alnum:]]" (string char))
                                 (concat "\\(?:\\`\\|[^[:alnum:]]\\)" letter))
                                (t letter))
                     (setq first nil))))
               word "")))

(defun +fuzzy-match-starts (word regexp string)
  "Return (COST . POSITIONS) if WORD matches the starts of words in STRING.
REGEXP is from `+fuzzy-starts-regexp'.  The cost is 10 for each word of
STRING without a match, so initials of the whole name are the best."
  (let ((case-fold-search completion-ignore-case))
    (when (string-match regexp string)
      (let ((positions (cl-loop for group from 1 to (length word)
                                collect (match-beginning group)))
            (start 0) (missed 0))
        (while (string-match "[[:alnum:]]+" string start)
          (let ((beginning (match-beginning 0)))
            (setq start (match-end 0))
            (unless (cl-loop for position in positions
                             thereis (and (<= beginning position)
                                          (< position start)))
              (setq missed (1+ missed)))))
        (cons (* 10 missed) positions)))))

(defun +fuzzy-match-part (word regexp string)
  "Return (COST . POSITIONS) of WORD in STRING, or nil.
REGEXP is as for `+fuzzy-match-starts'."
  (or (+fuzzy-match-starts word regexp string)
      (when-let* ((match (completion--flex-cost word string t)))
        (cons (+ 200 (car match)) (cdr match)))))

(defun +fuzzy-match (word regexp string name)
  "Return (COST . POSITIONS) of WORD in STRING, or nil.
REGEXP is as for `+fuzzy-match-starts'.  Prefer a match after the
position NAME."
  (if-let* (((or (= name 0) (not (string-search "/" word))))
            (match (+fuzzy-match-part word regexp (substring string name))))
      (if (= name 0) match
        (cons (car match) (mapcar (lambda (position) (+ position name))
                                  (cdr match))))
    (when-let* (((> name 0))
                (match (+fuzzy-match-part word regexp string)))
      (cons (+ 1000 (car match)) (cdr match)))))

(defun +fuzzy-score (words string)
  "Return (COST . POSITIONS) of WORDS in STRING; a lower cost is better.
WORDS are lists of a word, whether to ignore its case, and its regexp
from `+fuzzy-starts-regexp'.  Each of them matches other letters than
those before it, if possible."
  (let ((name (if (and (string-search "/" string)
                       (string-match "\\`[^ ]*/\\([^ /]+/?\\)\\'" string))
                  (match-beginning 1)
                0))
        (rest string) (cost 0) positions)
    (while words
      (let* ((word (nth 0 (car words)))
             (completion-ignore-case (nth 1 (car words)))
             (regexp (nth 2 (car words)))
             (match (or (+fuzzy-match word regexp rest name)
                        (when-let* (((not (eq rest string)))
                                    (match (+fuzzy-match word regexp string name)))
                          (cons (+ 2000 (car match)) (cdr match)))
                        ;; It matches only as a regexp.
                        '(3000))))
        (setq cost (+ cost (car match))
              positions (append (cdr match) positions)
              words (cdr words))
        (when (and words (cdr match))
          (when (eq rest string)
            (setq rest (copy-sequence string)))
          (dolist (position (cdr match))
            (aset rest position ?\0)))))
    (cons cost (delete-dups positions))))

(defun +fuzzy-highlight (regexps string)
  "Highlight what matched in STRING, also REGEXPS, and return it."
  (when regexps
    (setq string (car (orderless-highlight-matches regexps (list string)))))
  (dolist (position (cdr (get-text-property 0 '+fuzzy-score string)) string)
    (add-face-text-property position (1+ position) 'completions-common-part
                            nil string)))

(defun +fuzzy-all-completions (string table pred _point)
  "Return the completions of STRING in TABLE that satisfy PRED, with scores."
  (let* ((orderless-matching-styles '(orderless-regexp orderless-flex))
         (found (orderless-filter string table pred))
         ;; In file names, only what is after the last slash is completed.
         (start (car (completion-boundaries string table pred "")))
         (input (substring string start))
         words others)
    (dolist (word (if (functionp orderless-component-separator)
                      (funcall orderless-component-separator input)
                    (split-string input orderless-component-separator t)))
      (cond ((string-empty-p word))
            ;; Regexps, and words with a meaning for Orderless, like !this.
            ((string-match-p "\\`[!&%,=^~]\\|[!&%,=^~]\\'\\|[][\\*+?$]" word)
             (push word others))
            (t (push (list word
                           (let ((case-fold-search nil))
                             (not (string-match-p "[[:upper:]]" word)))
                           (+fuzzy-starts-regexp word))
                     words))))
    (when words
      ;; The longest word is the hardest to match, so it chooses first.
      (setq words (sort words :key (lambda (word) (- (length (car word))))))
      (setq found (mapcar (lambda (candidate)
                            (propertize candidate '+fuzzy-score
                                        (+fuzzy-score words candidate)))
                          found)))
    (when found
      (let ((highlight (apply-partially
                        #'+fuzzy-highlight
                        (and others (cdr (orderless-compile
                                          (string-join (nreverse others) " ")))))))
        (if completion-lazy-hilit
            (setq completion-lazy-hilit-fn highlight)
          (setq found (mapcar (lambda (candidate)
                                (funcall highlight (copy-sequence candidate)))
                              found))))
      (nconc found start))))

(defun +fuzzy-try-completion (string table pred point)
  "Complete STRING in TABLE with PRED and POINT if there is only one match."
  (let ((orderless-matching-styles '(orderless-regexp orderless-flex)))
    (orderless-try-completion string table pred point)))

(defun +fuzzy-adjust-metadata (metadata)
  "Make METADATA sort completions by their score.
Those with the same score stay in the usual order, recent ones first.
Groups, like the sources of `consult-buffer', stay in their usual order:
completions are sorted only within them."
  (let ((sort-usual (or (completion-metadata-get metadata 'display-sort-function)
                        (bound-and-true-p vertico-sort-function)
                        #'identity))
        (group (completion-metadata-get metadata 'group-function)))
    `(metadata
      (display-sort-function
       . ,(lambda (candidates)
            (let ((candidates (funcall sort-usual candidates)))
              (if (and candidates (get-text-property 0 '+fuzzy-score (car candidates)))
                  (let ((ranks (make-hash-table :test #'equal)))
                    (when group
                      (dolist (candidate candidates)
                        (let ((title (funcall group candidate nil)))
                          (unless (gethash title ranks)
                            (puthash title (hash-table-count ranks) ranks)))))
                    (sort candidates
                          :key (lambda (candidate)
                                 (let ((score (car (get-text-property
                                                    0 '+fuzzy-score candidate))))
                                   (if group
                                       (cons (gethash (funcall group candidate nil) ranks)
                                             score)
                                     score)))))
                candidates))))
      ,@(cdr metadata))))

;; These run for every candidate.
(dolist (function '(+fuzzy-match-starts +fuzzy-match-part +fuzzy-match
                    +fuzzy-score +fuzzy-all-completions))
  (unless (compiled-function-p (symbol-function function))
    (byte-compile function)))

(add-to-list 'completion-styles-alist
             '(+fuzzy +fuzzy-try-completion +fuzzy-all-completions
                      "Words in any order, each matched fuzzily, best first."))
(put '+fuzzy 'completion--adjust-metadata #'+fuzzy-adjust-metadata)
(setq completion-styles '(+fuzzy))
;; In lines of text, almost everything would match, and their order matters.
(dolist (category '(consult-location consult-grep))
  (add-to-list 'completion-category-overrides `(,category (styles orderless))))

(use-package vertico
  :hook (after-init . vertico-mode)
  :config
  (define-key vertico-map "\r" #'vertico-directory-enter)
  (define-key vertico-map "\d" #'vertico-directory-delete-char)
  (define-key vertico-map "\M-\d" #'vertico-directory-delete-word)
  (add-hook 'rfn-eshadow-update-overlay-hook #'vertico-directory-tidy)
  (vertico-mouse-mode +1)

  ;; Configure how vertico is displayed on a per-category or
  ;; per-command basis.
  (setq vertico-multiform-commands
        '((consult-imenu buffer indexed)
          (consult-line buffer)
          (consult-line-multi buffer)))
  (setq vertico-multiform-categories
        '((consult-grep buffer)))
  (vertico-multiform-mode t)

  ;; Emacs requires the point to be always in the view.  When the
  ;; point is near the modeline, pressing e.g. M-x will cause a
  ;; recenter, which is annoying.
  (defun +move-point-to-the-beginning-of-the-window ()
    (dolist (win (window-list))
      (let ((buf (window-buffer)))
        (with-current-buffer buf
          (unless (minibufferp)
            (goto-char (window-start win))
            (push-mark))))))
  (defun +restore-saved-point ()
    (dolist (win (window-list))
      (let ((buf (window-buffer win)))
        (unless (minibufferp)
          (with-current-buffer buf
          (pop-mark))))))
  ;; Unfortunately, this does not work yet.
  ;; (add-hook 'minibuffer-setup-hook #'+move-point-to-the-beginning-of-the-window)
  ;; (add-hook 'minibuffer-exit-hook #'+restore-saved-point)

  ;; vertico-repeat
  (add-hook 'minibuffer-setup-hook #'vertico-repeat-save)
  (keymap-set vertico-map "C-r" #'vertico-repeat)
  (keymap-set vertico-map "C-s" #'vertico-repeat-next)
  (with-eval-after-load 'vertico-repeat
    (setq vertico-repeat-filter
          (remove 'execute-extended-command
                  (remove 'execute-extended-command-for-buffer
                          vertico-repeat-filter))))
  )

(use-package vertico-posframe
  :disabled
  :after (vertico)
  :hook (vertico-mode . vertico-posframe-mode)
  :config
  (setq vertico-posframe-border-width 3))

(use-package marginalia
  :demand t
  :config
  (marginalia-mode))

(use-package nerd-icons-completion
  :config
  (nerd-icons-completion-mode))

(use-package embark
  :bind
  (("C-," . embark-act)
   ("C-." . embark-dwim)
   ("C-h B" . embark-bindings)
   :map minibuffer-mode-map
   ("C-c C-o" . embark-export)  ;; This is the default binding of Ivy-Occur
   )
  :config
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none)))))

(use-package consult
  :bind
  ;; ctl-x-map
  (("C-x M-:" . consult-complex-command)
   ("C-x b" . consult-buffer)
   ("C-x 4 b" . consult-buffer-other-window)
   ("C-x 5 b" . consult-buffer-other-frame)
   ("C-x r b" . consult-bookmark)
   
   ;; goto-map
   ("M-g e" . consult-compile-error)
   ("M-g f" . consult-flymake)
   ("M-g g" . consult-goto-line)
   ("M-g M-g" . consult-goto-line)
   ("M-g o" . consult-outline)
   ("M-g m" . consult-mark)
   ("M-g k" . consult-global-mark)
   ("M-g i" . consult-imenu)
   ("M-g I" . consult-imenu-multi)
   
   ;; search-map
   ("M-s d" . consult-find)
   ("M-s D" . consult-locate)
   ("M-s g" . consult-grep)
   ("M-s G" . consult-git-grep)
   ("M-s r" . consult-ripgrep)
   ("M-s l" . consult-line)
   ("M-s L" . consult-line-multi)
   ("M-s k" . consult-keep-lines)
   ("M-s u" . consult-focus-lines)

   ;; isearch related
   ("M-s e" . consult-isearch-history)
   :map isearch-mode-map
   ("M-e" . consult-isearch-history)         ;; orig. isearch-edit-string
   ("M-s e" . consult-isearch-history)       ;; orig. isearch-edit-string
   ("M-s l" . consult-line)                  ;; needed by consult-line to detect isearch
   ("M-s L" . consult-line-multi)            ;; needed by consult-line to detect isearch
   )
  
  :hook
  (completion-list-mode . consult-preview-at-point-mode)

  :init

  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)

  :config
  (setq consult-narrow-key "<")
  (setq consult-async-min-input 1)
  (setq consult-async-refresh-delay 0.05)
  (setq consult-async-input-throttle 0.1)
  (setq consult-async-input-debounce 0.05)

  ;; vertico-posframe overlaps with the matched line.
  (defun k|recenter-around-top ()
    "Equivalent to `recenter-top-bottom' with argument 0.2."
    (recenter (round (* 0.2 (window-height))) t))
  (setq consult-after-jump-hook '(k|recenter-around-top)))

(use-package embark-consult
  :after (embark consult)
  :hook
  (embark-consult-mode . consult-preview-at-point-mode))

(use-package minibuffer
  :ensure nil
  :config
  (setq read-answer-short t)
  (setq resize-mini-windows 'grow-only)
  (setq enable-recursive-minibuffers t)
  (setq read-buffer-completion-ignore-case t)
  (setq read-file-name-completion-ignore-case t)
  (setq completion-category-defaults nil)
  (setq completions-format 'vertical)
  (setq-default completion-at-point-functions nil))

;; Additional capf.
(use-package cape
  :demand t
  :config
  (add-to-list 'completion-at-point-functions #'cape-file)
  ;;(add-to-list 'completion-at-point-functions #'cape-tex)
  (add-to-list 'completion-at-point-functions #'cape-dabbrev)
  ;;(add-to-list 'completion-at-point-functions #'cape-keyword)
  ;;(add-to-list 'completion-at-point-functions #'cape-sgml)
  ;;(add-to-list 'completion-at-point-functions #'cape-rfc1345)
  (add-to-list 'completion-at-point-functions #'cape-abbrev)
  ;;(add-to-list 'completion-at-point-functions #'cape-ispell)
  ;;(add-to-list 'completion-at-point-functions #'cape-dict)
  ;;(add-to-list 'completion-at-point-functions #'cape-symbol)
  ;;(add-to-list 'completion-at-point-functions #'cape-line)
  )

(use-package corfu
  :demand t
  :custom
  (corfu-auto t)
  (corfu-quit-no-match t)
  (corfu-preview-current t)
  (corfu-cycle t)
  (corfu-preselect 'valid)
  :bind (:map corfu-map
              ("<return>" . nil)
              ("<escape>" . corfu-quit)
              ("M-d" . corfu-popupinfo-documentation)
              ("M-l" . corfu-info-location))
  :init
  (global-corfu-mode)
  (corfu-popupinfo-mode)
  (corfu-history-mode)
  :config
  ;; Let RET be newlines.
  (define-key corfu-map (kbd "RET") nil))

(use-package nerd-icons-corfu
  :after (corfu)
  :config
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

(use-package kind-icon
  :disabled
  :after (corfu)
  :custom
  (kind-icon-default-face 'corfu-default)
  :config
  (add-to-list 'corfu-margin-formatters #'kind-icon-margin-formatter))

(use-package corfu-terminal
  :if (and (not (display-graphic-p))     ; not GUI
           (not (fboundp 'tty-tip-mode)) ; not compiled with tty child frames
           )
  :demand t
  :init
  (corfu-terminal-mode))

(use-package capf-autosuggest
  :hook ((comint-mode . capf-autosuggest-mode)))

(provide 'prelude-completion)
