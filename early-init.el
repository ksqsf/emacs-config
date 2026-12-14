;;; -*- lexical-binding: t; -*-

;; Restore dumped load-path
(when (boundp '+saved-load-path-during-dump)
  (message "Starting from a dump file...")
  (setq load-path +saved-load-path-during-dump))

;; Set package archives. Possibly set mirrors.
(defconst +i-am-in-china+ nil)
(with-eval-after-load 'package
  (if +i-am-in-china+
      (setq package-archives '(("gnu" . "https://mirrors.ustc.edu.cn/elpa/gnu/")
                           ("nongnu" . "https://mirrors.ustc.edu.cn/elpa/nongnu/")
                           ("melpa" . "https://mirrors.ustc.edu.cn/elpa/melpa/")))
    (add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/"))))

(setq package-quickstart t)
(setq package-quickstart-file (expand-file-name "var/package-quickstart.el" user-emacs-directory))

;; Set frame parameters early to prevent flickering.
(setq default-frame-alist
      '((height . 50)
        (width . 120)
        (vertical-scroll-bars . nil)
        (tool-bar-mode . nil)
        (alpha . 0.95)))

;; Must be set before loading use-package
(setq use-package-enable-imenu-support t)

;; Customization file
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))

;; User lisp directory (since Emacs 31)
;; Call `prepare-user-lisp' to update autoloads.
(setq user-lisp-auto-scrape nil)
(setq user-lisp-directory (expand-file-name "lisp" user-emacs-directory))

;; Don't use all of my CPU cores
(setq native-comp-async-jobs-number 1)

;; On WSL, `exec-path' has many slow directories of Windows.  Packages look
;; for programs when they are loaded, so leave these out during startup.
(let ((windows (seq-filter (lambda (dir) (string-prefix-p "/mnt/" dir)) exec-path)))
  (when windows
    (setq exec-path (seq-difference exec-path windows))
    (add-hook 'emacs-startup-hook
              (lambda () (setq exec-path (append exec-path windows))))))
