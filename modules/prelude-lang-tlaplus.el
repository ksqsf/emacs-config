;;; -*- lexical-binding: t; -*-

;; Needs Java and tla2tools.jar.
(use-package tlaplus-mode
  :ensure nil
  :mode (("\\.tla\\'" . tlaplus-mode)
         ("\\.cfg\\'" . tlaplus-cfg-mode-maybe)))

(provide 'prelude-lang-tlaplus)
