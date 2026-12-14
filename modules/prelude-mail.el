;; -*- lexical-binding: t; -*-

;; Be sure to customize:
;; * user-full-name       will be displayed on all emails you send
;; * user-mail-address    the primary, default mail address

;; For incoming news/mails, consider customizing:
;; * gnus-secondary-select-methods

;; For sending mails, consider customizing:
;; * message-alternative-emails
;; * smtpmail-servers-requiring-authorization

(use-package gnus
  :commands (gnus)
  :ensure nil
  :hook (((gnus-group-mode
           gnus-summary-mode
           gnus-article-mode)
          . hl-line-mode))
  :bind ((:map gnus-summary-mode-map
              ("m" . gnus-summary-mark-as-processable)
              ("T m" . gnus-uu-mark-thread)
              ("u" . gnus-summary-unmark-as-processable)
              ("U" . gnus-summary-unmark-all-as-processable)
              ("D" . gnus-summary-delete-article)
              ("R" . gnus-summary-move-article)
              ("C-c C-c" . +gnus-summary-copy-permalink))
              (:map gnus-article-mode-map
              ("C-c C-c" . +gnus-article-copy-permalink)))
  :config
  (setq gnus-use-cache t)
  (setq gnus-use-scoring t)
  (setq gnus-use-adaptive-scoring t)
  (setq gnus-suppress-duplicates t)
  (setq gnus-novice-user nil)
  (setq gnus-expert-user t)
  (setq gnus-interactive-exit 'quiet)
  (setq gnus-inhibit-startup-message t)
  (setq gnus-select-method '(nnnil ""))
  (setq gnus-secondary-select-methods '((nntp "news.gmane.io")
                                        (nntp "nntp.lore.kernel.org")))
  ;;; Startup functions
  (setq gnus-save-killed-list nil)
  (setq gnus-check-new-newsgroups 'ask-server)
  ;; No other newsreader is used.
  (setq gnus-save-newsrc-file nil)
  (setq gnus-read-newsrc-file nil)
  (setq gnus-subscribe-newsgroup-method 'gnus-subscribe-zombies)
  ;; Emacs 28 introduces a unified query lang
  (setq gnus-search-use-parsed-queries t)
  ;;; Article mode for Gnus
  (setq gnus-visible-headers (rx line-start
                                 (or "From"
                                     "Subject"
                                     "Mail-Followup-To"
                                     "Date"
                                     "To"
                                     "Cc"
                                     "Newsgroups"
                                     "Message-ID"
                                     "User-Agent"
                                     "X-Mailer"
                                     "X-Newsreader")
                                 ":"))
  (setq gnus-article-sort-functions '((not gnus-article-sort-by-number)
                                 (not gnus-article-sort-by-date)))
  (setq gnus-article-browse-delete-temp t)
  ;; Display more MINE stuff
  (setq gnus-mime-display-multipart-related-as-mixed t)
  ;;; Asynchronous support for Gnus
  (setq gnus-asynchronous t)
  (setq gnus-use-header-prefetch t)
  ;;; Cache interface for Gnus
  (setq gnus-cache-enter-articles '(ticked dormant unread))
  (setq gnus-cache-remove-articles '(read))
  (setq gnus-cacheable-groups "^\\(nntp\\|nnimap\\)")
  ;; Display smileys
  (setq smiley-style 'emoji)
  (setq gnus-treat-display-smileys t)
  ;; GMail convenience
  (setq gnus-parameters
        '(("^nnimap\\+gmail:INBOX$"
           (display . 100)
           (total-expire . t))            ; auto-expiry after 7 days
          ("^nnimap\\+gmail:\\[Gmail\\]/Sent Mail$"
           (display . 50))))
  ;; Prefer plain-text
  (setq mm-discouraged-alternatives '("text/html" "text/richtext"))
  ;; INBOX
  (setq gnus-permanently-visible-groups ":INBOX$"))

;; Group mode commands for Gnus
(use-package gnus-group
  :ensure nil
  :defer t
  :hook (gnus-group-mode . gnus-topic-mode)
  :bind ((:map gnus-topic-mode-map
              ("TAB" . nil)
              ("<tab>" . nil)))
  :config
  (require 'gnus-topic)
  ;;          indentation ------------.
  ;;  #      process mark ----------. |
  ;;                level --------. | |
  ;;           subscribed ------. | | |
  ;;  %          new mail ----. | | | |
  ;;  *   marked articles --. | | | | |
  ;;                        | | | | | |  Ticked    New     Unread  open-status Group
  (setq gnus-group-line-format "%M%m%S%L%p%P %1(%7i%) %3(%7U%) %3(%7y%) %4(%B%-45G%) %d\n")
  (setq gnus-group-sort-function '(gnus-group-sort-by-level gnus-group-sort-by-alphabet)))

;; Summary mode commands for Gnus
(use-package gnus-sum
  :ensure nil
  :defer t
  :hook (gnus-select-group . gnus-group-set-timestamp)
  :config
  ;; Pretty marks
  (setq gnus-sum-thread-tree-root            "┌ ")
  (setq gnus-sum-thread-tree-false-root      "◌ ")
  (setq gnus-sum-thread-tree-single-indent   "◎ ")
  (setq gnus-sum-thread-tree-vertical        "│")
  (setq gnus-sum-thread-tree-indent          "  ")
  (setq gnus-sum-thread-tree-leaf-with-other "├─►")
  (setq gnus-sum-thread-tree-single-leaf     "╰─►")
  ;; Loose threads
  (setq gnus-summary-make-false-root 'adopt)
  (setq gnus-simplify-subject-functions '(gnus-simplify-subject-re gnus-simplify-whitespace))
  (setq gnus-summary-thread-gathering-function 'gnus-gather-threads-by-subject)
  ;; Filling in threads
  (setq gnus-fetch-old-headers 2)
  (setq gnus-fetch-old-ephemeral-headers 2)
  (setq gnus-build-sparse-threads 'some)
  ;; More threading
  (setq gnus-show-threads t)
  (setq gnus-thread-indent-level 2)
  (setq gnus-thread-hide-subtree nil)
  ;; Sorting
  (setq gnus-thread-sort-functions '(gnus-thread-sort-by-most-recent-date))
  (setq gnus-subthread-sort-functions '(gnus-thread-sort-by-date))
  ;; Viewing
  (setq gnus-view-pseudos 'automatic)
  (setq gnus-view-pseudos-separately t)
  (setq gnus-view-pseudo-asynchronously t)
  ;; No auto select
  (setq gnus-auto-select-first nil)
  (setq gnus-auto-select-next nil)
  (setq gnus-paging-select-next nil))

;; Summary lines like those of `lifestream': headings for days, the time,
;; the subject, and dimmed senders at the right.
(defface +gnus-day '((t :inherit (bold font-lock-keyword-face)))
  "Face for day headings in the summary."
  :group 'faces)

(defun +gnus-day-heading (time)
  "Return the heading for the day of TIME."
  (let ((text (format-time-string
               (if (equal (format-time-string "%Y" time) (format-time-string "%Y"))
                   "%a %d %b" "%a %d %b %Y")
               time)))
    (pcase (- (time-to-days nil) (time-to-days time))
      (0 (concat "Today · " text))
      (1 (concat "Yesterday · " text))
      (_ text))))

(defun +gnus-insert-heading (position heading first)
  "Show HEADING above the line at POSITION, after a blank line unless FIRST.
This is an overlay, as Gnus counts on its lines."
  (let ((overlay (make-overlay position position)))
    (overlay-put overlay '+gnus-day t)
    (overlay-put overlay 'before-string
                 (concat (if first "" "\n") (propertize heading 'face '+gnus-day) "\n"))))

(defvar gnus-newsgroup-data)
(defvar gnus-thread-sort-functions)
(defvar gnus-show-threads)
(declare-function gnus-date-get-time "gnus-util" (date))
(declare-function gnus-data-pos "gnus-sum" (data))
(declare-function gnus-data-header "gnus-sum" (data))
(declare-function gnus-data-level "gnus-sum" (data))
(declare-function mail-header-date "nnheader" (header))

(defun +gnus-article-time (header)
  "Return the time of the article with HEADER, or nil."
  (and (vectorp header)
       (let ((date (mail-header-date header)))
         (and (stringp date) (not (equal date ""))
              (ignore-errors (gnus-date-get-time date))))))

(defun gnus-user-format-function-T (header)
  "Return the time of day of the article with HEADER."
  (let ((time (+gnus-article-time header)))
    (if time (format-time-string "%H:%M" time) "")))

(defun +gnus-summary-days ()
  "Show a heading above the threads of each day.
The day is that of the latest article.  Older ones show their date."
  (remove-overlays (point-min) (point-max) '+gnus-day t)
  (when (and gnus-show-threads
             (seq-intersection (ensure-list gnus-thread-sort-functions)
                               '(gnus-thread-sort-by-most-recent-date
                                 gnus-thread-sort-by-date)))
    (let ((data gnus-newsgroup-data) last (first t))
      (while data
        (let ((thread (list (pop data))) latest)
          (while (and data (> (gnus-data-level (car data)) 0))
            (push (pop data) thread))
          (setq thread
                (mapcar (lambda (article)
                          (let ((time (+gnus-article-time (gnus-data-header article))))
                            (when (and time (or (null latest) (time-less-p latest time)))
                              (setq latest time))
                            (cons (gnus-data-pos article) time)))
                        (nreverse thread)))
          (when latest
            (let ((day (time-to-days latest)))
              (unless (eql day last)
                (save-excursion
                  (goto-char (caar thread))
                  (+gnus-insert-heading (pos-bol) (+gnus-day-heading latest) first))
                (setq last day first nil))
              (pcase-dolist (`(,position . ,time) thread)
                (when (and time (/= (time-to-days time) day))
                  (+gnus-summary-show-date position time))))))))))

(defun +gnus-summary-show-date (position time)
  "Show the date of TIME in place of the time of day at POSITION."
  (save-excursion
    (goto-char position)
    (when (re-search-forward " \\([0-9][0-9]:[0-9][0-9]\\) " (pos-eol) t)
      (with-silent-modifications
        (put-text-property (1- (match-beginning 1)) (match-end 1) 'display
                           (propertize (format-time-string "%d %b" time)
                                       'face 'shadow))))))

(with-eval-after-load 'gnus-sum
  (setq gnus-face-4 'shadow
        gnus-summary-line-format "%U%R %4{%6uT%}  %B%~(max-right 50)s%66=%4{%~(max-right 28)f%}\n")
  (add-hook 'gnus-summary-prepared-hook #'+gnus-summary-days))

(use-package message
  :ensure nil
  :defer t
  :hook (message-mode . auto-fill-mode)
  :bind (:map message-mode-map
              ("C-o" . message-split-line))
  :config
  (setq message-user-fqdn nil)
  (setq message-kill-buffer-on-exit t)
  (setq message-signature user-full-name)
  (setq message-mail-alias-type 'ecomplete)
  (setq message-send-mail-function #'message-use-send-mail-function)
  (setq send-mail-function #'+smtp-send-it)

  ;; Some default settings
  (setq smtpmail-smtp-server "smtp.gmail.com")
  (setq smtpmail-smtp-user user-mail-address)
  (setq smtpmail-smtp-service 587))

;;
;; Smarter SMTP settings
;;
(defvar +smtp-accounts nil
  "List of SMTP accounts.

An SMTP account is specified as a list:
(FROM SMTP-SERVER SMTP-PORT SMTP-STREAM-TYPE SMTP-USER)

The password (if needed) is determined from authinfo with AUTH-LOGIN.

FROM is the 'From' field of the message.  SMTP-SERVER, SMTP-PORT,
SMTP-STREAM-TYPE, and SMTP-USER correspond to 'smtpmail-smtp-server',
'smtpmail-smtp-service', 'smtpmail-stream-type', and
'smtpmail-smtp-user'.

SMTP-USER is optional, and defaults to FROM.

Consider customizing 'message-alternative-emails' if you use multiple
accounts.")

(defun +smtp-send-it ()
  "Send an E-mail with the SMTP user determined from From."
  (require 'smtpmail)
  (let* ((from (message-fetch-field "From"))
         (address (and from (cadr (mail-extract-address-components from))))
         (account (assoc address +smtp-accounts)))
    (unless account
      (user-error "No SMTP account for %s" address))
    (let ((smtpmail-smtp-server (nth 1 account))
          (smtpmail-smtp-service (nth 2 account))
          (smtpmail-stream-type (nth 3 account))
          (smtpmail-smtp-user (or (nth 4 account) address)))
      (smtpmail-send-it))))

(defvar +gnus-permalink-templates
  '(("gmane.emacs.bugs" "https://yhetil.org/emacs-bugs/%M")
    ("gmane.emacs.devel" "https://yhetil.org/emacs-devel/%M")
    ("gmane.emacs.help" "https://yhetil.org/emacs-user/%M")
    ("gmane.emacs.tangents" "https://yhetil.org/emacs-tangents/%M")
    ("gmane.emacs.orgmode" "https://yhetil.org/orgmode/%M")
    ("gmane.lisp.guile.bugs" "https://yhetil.org/guile-bugs/%M")
    ("gmane.lisp.guile.devel" "https://yhetil.org/guile-devel/%M")
    ("gmane.lisp.guile.user" "https://yhetil.org/guile-user/%M")
    ("gmane.comp.gnu.guix.bugs" "https://yhetil.org/guix-bugs/%M")
    ("gmane.mail.public-inbox.general" "https://yhetil.org/meta/%M")
    ("gmane.mail.notmuch.general" "https://yhetil.org/notmuch/%M")
    ("gmane.comp.gnu.guix.devel" "https://yhetil.org/guix-devel/%M")
    ("gmane.comp.gnu.guix.patches" "https://yhetil.org/guix-patches/%M")
    ("gmane.comp.gnu.guix.help" "https://yhetil.org/guix-user/%M")
    ("org.kernel.vger.linux-kernel" "https://lore.kernel.org/lkml/%M")
    ("dev.linux.lists.lkmm" "https://lore.kernel.org/lkmm/%M")
    ("org.kernel.vger.rcu" "https://lore.kernel.org/rcu/%M")
    ("gmane.comp.version-control.git" "https://lore.kernel.org/git/%M")
    ("org.kernel.vger.git" "https://lore.kernel.org/git/%M"))
  "Templates for copying the permalink of an article.

%M   Message-ID.")

(defun +gnus-copy-permalink (group message-id)
  "Copy the archive permalink for MESSAGE-ID in GROUP."
  (let ((template (cadr (assoc (gnus-group-real-name group) +gnus-permalink-templates)))
        (id (and (stringp message-id) (string-trim message-id))))
    (unless template
      (user-error "Don't know the permalink format for %s" group))
    (when (and id
               (string-prefix-p "<" id)
               (string-suffix-p ">" id))
      (setq id (substring id 1 -1)))
    (when (or (null id) (string-empty-p id))
      (user-error "This article has no Message-ID"))
    (let ((permalink
           (replace-regexp-in-string
            "%M" (url-hexify-string id) template t t)))
      (kill-new permalink)
      (message "Copied: %s" permalink))))

(defun +gnus-summary-copy-permalink ()
  "Copy the current Gnus summary article's archive permalink."
  (interactive)
  (unless (derived-mode-p 'gnus-summary-mode)
    (user-error "Not in a Gnus summary buffer"))
  (let ((header (gnus-summary-article-header)))
    (+gnus-copy-permalink gnus-newsgroup-name
                          (and header (mail-header-id header)))))

(defun +gnus-article-copy-permalink ()
  "Copy the displayed Gnus article's archive permalink."
  (interactive)
  (unless (derived-mode-p 'gnus-article-mode)
    (user-error "Not in a Gnus article buffer"))
  (let ((summary (get-buffer gnus-summary-buffer))
        (message-id
         (save-excursion
           (save-restriction
             (widen)
             (goto-char (point-min))
             (mail-fetch-field "message-id")))))
    (unless (buffer-live-p summary)
      (user-error "No live Gnus summary buffer"))
    (+gnus-copy-permalink
     (buffer-local-value 'gnus-newsgroup-name summary)
     message-id)))

(use-package nngithub
  :ensure nil
  :load-path "lisp/nngithub"
  :after gnus)

;; do not conflict with ecomplete
(add-hook 'message-mode-hook
          (lambda ()
            (setq-local corfu-auto 0)))

(provide 'prelude-mail)
