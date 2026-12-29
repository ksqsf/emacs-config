;;; wingman-agents.el --- Make agents follow `wingman-mode'  -*- lexical-binding: t; -*-

;;; Commentary:

;; Each agent gets the MCP server and a hook which refuses its built-in
;; file and shell tools while `wingman-mode' is on.  Both are given on
;; the command line, so they concern only sessions started from Emacs,
;; and do nothing while the mode is off.

;;; Code:

(require 'wingman-mcp)

(defconst wingman-agents--directory
  (file-name-directory (or load-file-name buffer-file-name)))

(defun wingman-agents--bridge (&rest arguments)
  "Return the command of the bridge, with more ARGUMENTS, as a list."
  (append (list "python3" wingman-mcp-bridge "--socket" (expand-file-name (wingman-mcp-socket)))
          arguments))

(defun wingman-agents--hook (matcher)
  "Return the hooks, as JSON data, for tools matching MATCHER."
  `((PreToolUse . [((matcher . ,matcher)
                    (hooks . [((type . "command")
                               (command . ,(mapconcat #'shell-quote-argument
                                                      (wingman-agents--bridge "--hook") " ")))]))])))

(defun wingman-agent-arguments (agent)
  "Return the arguments which make AGENT, a program, follow `wingman-mode'."
  (let ((server (wingman-agents--bridge)))
    (pcase agent
      ("claude"
       (list "--mcp-config"
             (json-serialize
              `((mcpServers . ((wingman . ((command . ,(car server)) (args . ,(vconcat (cdr server)))))))))
             "--settings"
             (json-serialize
              `((hooks . ,(wingman-agents--hook
                           "Bash|Read|Edit|Write|NotebookEdit|Grep|Glob|Agent|Task|EnterWorktree"))))
             "--allowedTools" "mcp__wingman"))
      ("codex"
       ;; Values are TOML.  Its strings and arrays may be written like JSON.
       ;; Codex asks the user once to trust the hook.
       (let ((hook (json-serialize (mapconcat #'shell-quote-argument
                                              (wingman-agents--bridge "--hook") " "))))
         (list "-c" (format "mcp_servers.wingman.command=%s" (json-serialize (car server)))
               "-c" (format "mcp_servers.wingman.args=%s" (json-serialize (vconcat (cdr server))))
               "-c" "mcp_servers.wingman.default_tools_approval_mode=\"approve\""
               "-c" (format "hooks.PreToolUse=[{matcher=\"Bash|apply_patch\",hooks=[{type=\"command\",command=%s}]}]"
                            hook))))
      ("agy"
       ;; It reads hooks only from files, but also from added directories.
       ;; Its MCP servers can only be configured globally, see `agy mcp add'.
       (let* ((directory (expand-file-name "agy/" wingman-directory))
              (file (expand-file-name ".agents/hooks.json" directory)))
         (make-directory (file-name-directory file) t)
         (write-region
          (json-serialize
           `((wingman . ,(wingman-agents--hook
                          (concat "run_command|shell_exec|send_command_input|view_file|view_file_outline"
                                  "|view_code_item|view_content_chunk|write_to_file|replace_file_content"
                                  "|multi_replace_file_content|edit_notebook|file_change|code_action"
                                  "|grep_search|find|find_by_name|code_search|list_dir|list_directory"
                                  "|delete_directory|move")))))
          nil file nil 'quiet)
         (list "--add-dir" (directory-file-name directory))))
      ("pi"
       (list "--extension" (expand-file-name "wingman-pi.ts" wingman-agents--directory))))))

(provide 'wingman-agents)
;;; wingman-agents.el ends here
