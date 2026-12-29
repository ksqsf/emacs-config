;;; wingman-mcp.el --- Offer the Wingman tools over MCP  -*- lexical-binding: t; -*-

;;; Commentary:

;; One JSON-RPC message per line over a Unix socket in a private
;; directory.  wingman-mcp-stdio.py connects an agent to it: it answers
;; the handshake itself, since it lives on while `wingman-mode' is off,
;; and first announces the directory in which the agent was started.

;;; Code:

(require 'wingman-core)

(defconst wingman-mcp-bridge
  (expand-file-name "wingman-mcp-stdio.py"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "The program which connects stdio to the socket.")

(defvar wingman-mcp--server nil)

(defun wingman-mcp-socket ()
  (expand-file-name "mcp.sock" wingman-directory))

(defun wingman-mcp-start ()
  "Listen for agents."
  (unless (process-live-p wingman-mcp--server)
    (let ((socket (wingman-mcp-socket)))
      (with-file-modes #o700 (make-directory wingman-directory t))
      (set-file-modes wingman-directory #o700)
      (when (file-exists-p socket)
        (when-let* ((other (ignore-errors
                             (make-network-process :name "wingman-probe" :family 'local
                                                   :service socket :noquery t))))
          (delete-process other)
          (user-error "Another Emacs is already serving %s" socket))
        (delete-file socket))
      (setq wingman-mcp--server
            (make-network-process :name "wingman-mcp" :server t :family 'local
                                  :service socket :coding 'binary :noquery t
                                  :filter #'wingman-mcp--filter
                                  :sentinel #'wingman-mcp--sentinel)))))

(defun wingman-mcp-clients ()
  "Return the connections of agents."
  (cl-remove-if-not (lambda (p) (and (process-get p 'wingman-client) (process-live-p p)))
                    (process-list)))

(defun wingman-mcp-stop ()
  "Stop listening and disconnect all agents."
  (when wingman-mcp--server
    (mapc #'delete-process (wingman-mcp-clients))
    (delete-process wingman-mcp--server)
    (setq wingman-mcp--server nil)
    (ignore-errors (delete-file (wingman-mcp-socket)))))

(defun wingman-mcp--sentinel (process _event)
  "Drop the calls of PROCESS when it goes away."
  (unless (process-live-p process)
    (dolist (call (process-get process 'calls))
      (wingman-cancel call))))

(defun wingman-mcp--filter (process string)
  (process-put process 'wingman-client t)
  (let* ((lines (split-string (concat (process-get process 'partial) string) "\n")))
    (process-put process 'partial (car (last lines)))
    (dolist (line (butlast lines))
      (unless (string-blank-p line)
        ;; Leave the filter: tools may take a while.
        (run-at-time 0 nil #'wingman-mcp--receive process line)))))

(defun wingman-mcp--receive (process line)
  (condition-case err
      (let ((message (json-parse-string (decode-coding-string line 'utf-8)
                                        :object-type 'alist :array-type 'list)))
        (wingman-mcp--handle process message))
    (json-error
     (wingman-mcp--send process `((id . :null)
                                  (error . ((code . -32700)
                                            (message . ,(error-message-string err)))))))))

(defun wingman-mcp--clean (text)
  "Replace the characters in TEXT which JSON cannot represent."
  (replace-regexp-in-string "[\ud800-\udfff\x110000-\x3fffff]" "\ufffd" text))

(defun wingman-mcp--send (process message)
  (when (process-live-p process)
    (process-send-string process (concat (json-serialize `((jsonrpc . "2.0") ,@message)) "\n"))))

(defun wingman-mcp--handle (process message)
  (let-alist message
    (cl-flet ((reply (result) (wingman-mcp--send process `((id . ,.id) (result . ,result)))))
      (pcase .method
        ("wingman/hello"
         (let ((default-directory (file-name-as-directory .params.cwd)))
           (process-put process 'root
                        (if-let* ((project (project-current)))
                            (expand-file-name (project-root project))
                          default-directory))))
        ("tools/list" (reply `((tools . ,(wingman-mcp--tools)))))
        ("tools/call" (wingman-mcp--call process .id .params.name .params.arguments))
        ("notifications/cancelled"
         (when-let* ((call (cl-find .params.requestId (process-get process 'calls)
                                    :key #'wingman-call-id :test #'equal)))
           (wingman-cancel call)))
        (_ (when .id
             (wingman-mcp--send process `((id . ,.id)
                                          (error . ((code . -32601) (message . "Method not found")))))))))))

(defun wingman-mcp--call (process id name args)
  (let* (call
         (reply (lambda (text error)
                  (process-put process 'calls (delq call (process-get process 'calls)))
                  (wingman-mcp--send
                   process
                   `((id . ,id)
                     (result . ((content . ,(vector `((type . "text") (text . ,(wingman-mcp--clean text)))))
                                (isError . ,(if error t :false)))))))))
    (if-let* ((root (process-get process 'root)))
        (progn
          (setq call (wingman-dispatch name args root process reply))
          (when (and call (not (wingman-call-done call)))
            (setf (wingman-call-id call) id)
            (process-put process 'calls (cons call (process-get process 'calls)))))
      (funcall reply "The bridge did not announce a directory" t))))

(defun wingman-mcp--tools ()
  "Describe the tools as MCP wants them."
  (vconcat
   (cl-loop for (name . tool) in (reverse wingman--tools)
            for params = (append (plist-get tool :params)
                                 '((reason string "Why you do this, one short sentence shown to the user")))
            collect
            `((name . ,name)
              (description . ,(plist-get tool :doc))
              (inputSchema
               . ((type . "object")
                  (properties . ,(cl-loop for (param type doc) in params
                                          collect `(,param . ((type . ,(symbol-name type))
                                                              (description . ,doc)))))
                  (required . ,(vconcat (cl-loop for (param _ _ optional) in params
                                                 unless optional
                                                 collect (symbol-name param))))))
              (annotations . ((readOnlyHint . ,(if (eq (plist-get tool :kind) 'read) t :false))))))))

(provide 'wingman-mcp)
;;; wingman-mcp.el ends here
