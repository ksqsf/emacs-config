;;; -*- lexical-binding: t; -*-
;;; Packages.
;;;
;;; package.el:
;;; * No version pinning

;; Mirrors moved to early-init.el

(setq package-menu-use-current-if-no-marks t)

;; use-package
(require 'use-package)

;; Set up use-package for user config
(setq use-package-always-ensure t)  ; All packages used have to be installed

;; Auto-suggest
(when (fboundp 'package-autosuggest-mode)
  (package-autosuggest-mode t))

;; Package menu UI
(setq package-menu-use-current-if-no-marks nil)

;; Prettify the package menu: the current line highlighted, and the
;; descriptions dimmed so the names stand out.
(with-eval-after-load 'package
  (set-face-attribute 'package-description nil :inherit 'shadow))
(add-hook 'package-menu-mode-hook #'hl-line-mode)

;; Marry package-vc with use-package.  Quelpa is too heavy.
(require 'vc-use-package)

;; Mask package-quickstart before doing batch operations
(advice-add 'package-menu-execute :around
            (lambda (oldfun &rest args)
              (let ((package-quickstart nil))
                (apply oldfun args))
              (when package-quickstart
                (package-quickstart-refresh))))

(provide 'prelude-package)
