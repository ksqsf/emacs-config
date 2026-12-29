;;; wingman.el --- Pair programming with an agent in Emacs  -*- lexical-binding: t; -*-

;;; Commentary:

;; `wingman-mode' lets agents work through this Emacs, over MCP.  The
;; design is described in GEMINI.md at the root of this repository.

;;; Code:

(require 'wingman-core)
(require 'wingman-edit)
(require 'wingman-shell)
(require 'wingman-context)
(require 'wingman-handback)
(require 'wingman-mcp)
(require 'wingman-agents)

(defvar-keymap wingman-command-map
  :doc "Commands to work with the agent."
  "w" #'wingman-mode
  "SPC" #'wingman-step
  "k" #'wingman-reject
  "p" #'wingman-pause
  "c" #'wingman-continue
  "o" #'wingman-take-over
  "b" #'wingman-hand-back
  "n" #'wingman-note
  "e" #'wingman-explain
  "." #'wingman-point-here
  "f" #'wingman-toggle-follow
  "v" #'wingman-set-pacing
  "l" #'wingman-slow-mode
  "t" #'wingman-timeline
  "s" #'wingman-shell
  "+" #'wingman-include-buffer
  "-" #'wingman-exclude-buffer)
(fset 'wingman-command-map wingman-command-map)

(defun wingman--lighter ()
  (format " ✈%s%s%s"
          (if wingman-slow-mode "~" "")
          (pcase wingman--state
            ('paused "‖") ('taken "✋")
            (_ (pcase wingman-pacing ('step "›") ('fast "»") (_ ""))))
          (if (or wingman--held (and wingman--current (wingman-call-approve wingman--current)))
              "?" "")))

;;;###autoload
(define-minor-mode wingman-mode
  "Let agents work in this Emacs, where you can watch and step in."
  :global t
  :group 'wingman
  :lighter (:eval (wingman--lighter))
  (if wingman-mode
      (condition-case err
          (progn
            (wingman-mcp-start)
            (wingman--set-state 'running)
            (setq wingman--follow t)
            (add-hook 'window-selection-change-functions #'wingman--watch-windows)
            (add-hook 'window-buffer-change-functions #'wingman--watch-windows)
            (add-hook 'kill-emacs-hook #'wingman-mcp-stop))
        (error (setq wingman-mode nil)
               (signal (car err) (cdr err))))
    (wingman-mcp-stop)
    (remove-hook 'window-selection-change-functions #'wingman--watch-windows)
    (remove-hook 'window-buffer-change-functions #'wingman--watch-windows)
    (remove-hook 'kill-emacs-hook #'wingman-mcp-stop)
    (when (overlayp wingman--cursor) (delete-overlay wingman--cursor))
    (when-let* ((window (wingman--window))) (wingman--delete-window window))))

(provide 'wingman)
;;; wingman.el ends here
