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
  ;; A tree like the server buffer: a dot and the group name under its
  ;; topic, then unread and ticked articles and the age of the last visit.
  (setq gnus-group-line-format "%p%P%uI%*%(%uN%)%uR\n")
  ;; Topics: a fold arrow, the name, and the unread count in the same column.
  (add-to-list 'gnus-topic-line-format-alist
               '(?T (+gnus-topic-label name visible indentation
                                       total-number-of-articles)
                    ?s))
  (setq gnus-topic-line-format "%T\n")
  (setq gnus-group-sort-function '(gnus-group-sort-by-level gnus-group-sort-by-alphabet)))

;; Group buffer lines

(defface +gnus-topic '((t :inherit (bold font-lock-keyword-face)))
  "Face for topic names in the group buffer."
  :group 'faces)

(defface +gnus-group-unread '((t :inherit bold))
  "Face for groups with unread articles in the group buffer."
  :group 'faces)

(defvar +gnus-group-name-width 48
  "Column at which group and topic names end in the group buffer.")

(defvar gnus-tmp-group)
(defvar gnus-tmp-marked)
(defvar gnus-tmp-number-of-unread)
(defvar gnus-tmp-qualified-group)
(defvar gnus-group-indentation)

(defun +gnus-unread (n)
  "Return the unread count N as a number, or nil when it is unknown."
  (cond ((numberp n) n)
        ((and (stringp n) (string-match-p "\\`[0-9]+\\'" n))
         (string-to-number n))))

(defun +gnus-pad (string width face)
  "Return STRING in FACE, truncated or padded to WIDTH columns."
  (propertize (truncate-string-to-width string (max 8 width) 0 ?\s "…")
              'face face))

(defun gnus-user-format-function-I (_)
  "Return the dot of the group: filled when it has unread articles."
  (let ((n (+gnus-unread gnus-tmp-number-of-unread)))
    (concat "  "
            (cond ((null n) (propertize "·" 'face 'shadow))
                  ((> n 0) (propertize "●" 'face 'font-lock-keyword-face))
                  (t (propertize "○" 'face 'shadow)))
            " ")))

(defun gnus-user-format-function-N (_)
  "Return the group name, bold when it has unread articles."
  (let ((n (+gnus-unread gnus-tmp-number-of-unread)))
    (+gnus-pad gnus-tmp-qualified-group
               (- +gnus-group-name-width 4 (string-width gnus-group-indentation))
               (cond ((null n) 'shadow)
                     ((> n 0) '+gnus-group-unread)
                     (t 'default)))))

(defun +gnus-age (time)
  "Return how long ago TIME was, briefly."
  (let ((s (float-time (time-subtract nil time))))
    (cond ((< s 3600) (format "%dm" (max 1 (/ s 60))))
          ((< s 86400) (format "%dh" (/ s 3600)))
          ((< s (* 86400 60)) (format "%dd" (/ s 86400)))
          ((< s (* 86400 365)) (format "%dmo" (/ s (* 86400 30))))
          (t (format "%dy" (/ s (* 86400 365)))))))

(defun +gnus-count-column (n face)
  "Return the count N right-aligned in FACE, blank unless positive."
  (if (and n (> n 0))
      (propertize (format "%6d" n) 'face face)
    "      "))

(defun gnus-user-format-function-R (_)
  "Return the unread and ticked articles and the age of the last visit."
  (let ((ticked (range-length (cdr (assq 'tick gnus-tmp-marked))))
        (time (gnus-group-timestamp gnus-tmp-group)))
    (concat (+gnus-count-column (+gnus-unread gnus-tmp-number-of-unread)
                                '+gnus-group-unread)
            (if (> ticked 0)
                (propertize (format "%5s" (format "★%d" ticked))
                            'face 'font-lock-warning-face)
              "     ")
            (propertize (format "%6s" (if time (+gnus-age time) ""))
                        'face 'shadow))))

(defun +gnus-topic-label (name visible indentation unread)
  "Return the line of topic NAME at INDENTATION with UNREAD articles.
VISIBLE is the empty string when the topic is not collapsed.
Every topic but the root one shows a blank line above it.  This is a
display property, as Gnus counts on its lines."
  (concat (if (equal indentation "") " " (propertize " " 'display "\n "))
          indentation
          (propertize (if (equal visible "") "▾ " "▸ ") 'face 'shadow)
          (+gnus-pad name (- +gnus-group-name-width 2 (string-width indentation))
                     '+gnus-topic)
          (+gnus-count-column unread 'shadow)))

;; Server buffer lines: a status dot, the server, its backend and flags.
;; The text uses `font-lock-face', as the buffer is fontified.

(defvar gnus-tmp-how)
(defvar gnus-tmp-name)
(defvar gnus-tmp-where)
(defvar gnus-tmp-status)
(defvar gnus-tmp-agent)
(defvar gnus-tmp-cloud)

(defun +gnus-server-status ()
  "Return a dot for the status of the server."
  (pcase gnus-tmp-status
    ("(opened)" (propertize "●" 'font-lock-face 'success))
    ("(closed)" (propertize "○" 'font-lock-face 'shadow))
    ("(offline)" (propertize "◌" 'font-lock-face 'warning))
    (_ (propertize "✕" 'font-lock-face 'error))))

(defun +gnus-server-label ()
  "Return the name, backend, status and flags of the server."
  (let* ((where (if (equal gnus-tmp-where "") nil gnus-tmp-where))
         (name (if (string-suffix-p ":" gnus-tmp-name) nil gnus-tmp-name))
         (shown (or where name "default"))
         (flags (string-join
                 (delq nil
                       (list (unless (equal gnus-tmp-status "(opened)")
                               (string-trim gnus-tmp-status "(" ")"))
                             (and (not (equal gnus-tmp-agent "")) "agent")
                             (and (not (equal gnus-tmp-cloud "")) "cloud")))
                 " · ")))
    (concat (propertize (truncate-string-to-width shown 32 0 ?\s "…")
                        'font-lock-face (if (or where name) 'bold 'shadow))
            "  "
            (propertize (format "%-10s" gnus-tmp-how)
                        'font-lock-face 'font-lock-type-face)
            (propertize flags 'font-lock-face 'shadow))))

(with-eval-after-load 'gnus-srvr
  (add-to-list 'gnus-server-line-format-alist '(?D (+gnus-server-status) ?s))
  (add-to-list 'gnus-server-line-format-alist '(?L (+gnus-server-label) ?s))
  (setq gnus-server-line-format "  %D  %*%(%L%)\n"))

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

(defvar +gnus-author-width 16
  "Width of the author column in the summary buffer.")

(defun gnus-user-format-function-a (header)
  "Return the author of the article with HEADER in a fixed-width column.
Prefer the display name over the address, and truncate by display width
so that wide characters stay aligned."
  (let* ((from (or (mail-header-from header) ""))
         ;; Gwene-style "@handle Display Name <...>": drop the handle.
         (from (replace-regexp-in-string "\\`\\s-*@[^ <]+ +\\([^ <]\\)" "\\1" from))
         (parts (ignore-errors (mail-extract-address-components from)))
         (name (string-trim (or (car parts)
                                (and (cadr parts)
                                     (car (split-string (cadr parts) "@")))
                                from))))
    (truncate-string-to-width name +gnus-author-width 0 ?\s "…")))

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
        gnus-summary-line-format "%U%R %4{%6uT%}  %4{%ua%}  %B%s\n")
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
