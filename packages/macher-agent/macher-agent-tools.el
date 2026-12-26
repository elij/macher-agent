;;; macher-agent-tools.el --- Pure gptel orchestration tools -*- lexical-binding: t; -*-

;;; Commentary:

;; Pure gptel orchestration tools for Macher Agent.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'gptel)
(require 'macher-agent-core)
(require 'macher-agent-presets)
(require 'macher-agent-gptel)

(declare-function gptel-abort "gptel-request" (buf))
(declare-function gptel-request "gptel-request" (&optional prompt &key callback buffer position context dry-run stream in-place system schema transforms fsm))
(declare-function gptel-make-fsm "gptel-request" (&rest args))
(declare-function gptel-make-tool "gptel-request" (&rest slots))
(declare-function gptel-get-tool "gptel-request" (name))
(declare-function gptel-tool-p "gptel-request" (object))
(declare-function gptel-tool-name "gptel-request" (tool))

(defvar gptel-request--handlers)
(defvar gptel-backend)
(defvar gptel-model)
(defvar gptel-tools)
(defvar gptel-use-tools)
(defvar gptel-use-context)
(defvar gptel-track-media)
(defvar gptel-include-reasoning)
(defvar gptel--request-params)

;;; Harness Issue Logging

(defcustom macher-agent-harness-issue-log-file
  (expand-file-name "macher-agent-harness-issues.md" user-emacs-directory)
  "Path to the persistent Markdown log file for `log_harness_issue'."
  :type 'file
  :group 'macher-agent)

(defun macher-agent-log-harness-issue (summary details &optional category severity context)
  "Log a harness issue with SUMMARY and DETAILS to the harness issue log.
Optional CATEGORY defaults to \"other\", SEVERITY defaults to \"medium\",
and CONTEXT defaults to the active buffer context.  Appends a timestamped
Markdown entry to `macher-agent-harness-issue-log-file', records a plist
entry in CONTEXT `:plugins' under `:harness-issues' when available, and
returns a concise confirmation string."
  (unless (and (stringp summary) (not (string-empty-p (string-trim summary))))
    (error "Harness issue `summary' must be a non-empty string"))
  (unless (and (stringp details) (not (string-empty-p (string-trim details))))
    (error "Harness issue `details' must be a non-empty string"))
  (unless (and (stringp macher-agent-harness-issue-log-file)
               (not (string-empty-p (string-trim macher-agent-harness-issue-log-file))))
    (error "`macher-agent-harness-issue-log-file' must be a non-empty file path string"))
  (let* ((sanitize-heading
          (lambda (str)
            (string-trim (replace-regexp-in-string "[\r\n]+" " " str))))
         (clean-summary (funcall sanitize-heading summary))
         (clean-details (string-trim details))
         (clean-category (if (and (stringp category)
                                  (not (string-empty-p (string-trim category))))
                             (funcall sanitize-heading category)
                           "other"))
         (clean-severity (if (and (stringp severity)
                                  (not (string-empty-p (string-trim severity))))
                             (funcall sanitize-heading severity)
                           "medium"))
         (timestamp (format-time-string "%Y-%m-%dT%H:%M:%SZ" nil t))
         (buf-name (buffer-name (current-buffer)))
         (ctx (or (and (macher-agent-valid-context-p context) context)
                  (macher-agent-resolve-context (current-buffer))))
         (ws-root (when (macher-agent-valid-context-p ctx)
                    (macher-agent-context-project-root ctx)))
         (log-file (expand-file-name (string-trim macher-agent-harness-issue-log-file)))
         (log-dir (file-name-directory log-file))
         (entry-text
          (concat
           (format "## [%s] [%s] [%s] %s\n\n"
                   timestamp clean-severity clean-category clean-summary)
           (format "- **Buffer**: `%s`\n" buf-name)
           (if (and (stringp ws-root) (not (string-empty-p ws-root)))
               (format "- **Workspace**: `%s`\n" ws-root)
             "")
           "\n"
           clean-details
           "\n\n---\n\n")))
    (when log-dir
      (make-directory log-dir t))
    (let ((coding-system-for-write 'utf-8-unix))
      (write-region entry-text nil log-file 'append 'silent))
    (when (macher-agent-valid-context-p ctx)
      (let* ((plugins (macher-agent-context-plugins ctx))
             (existing (when (macher-agent-plist-p plugins)
                         (plist-get plugins :harness-issues)))
             (record (list :timestamp timestamp
                           :severity clean-severity
                           :category clean-category
                           :buffer buf-name
                           :workspace ws-root
                           :summary clean-summary
                           :details clean-details
                           :file log-file)))
        (setf (macher-agent-context-plugins ctx)
              (plist-put (copy-sequence plugins)
                         :harness-issues
                         (append existing (list record))))))
    (format "Logged harness issue (%s/%s) to %s."
            clean-severity clean-category log-file)))

;;; Presentation Macro

(defmacro macher-agent-with-presentation-context (args &rest body)
  "Wrap BODY taking ARGS to bind `context' and route errors via callback.
Extracts `context' from active FSM or persistent buffer context."
  (declare (indent 1))
  (let ((fsm-sym (gensym "fsm-")))
    `(lambda (callback ,@args)
       (let* ((,fsm-sym (macher-agent-get-active-fsm))
              (context (or (when ,fsm-sym
                             (macher-agent-gptel-context-from-fsm ,fsm-sym))
                           (bound-and-true-p macher-agent-persistent-context)))
              (target-buf (when ,fsm-sym
                            (or (ignore-errors (plist-get (gptel-fsm-info ,fsm-sym) :buffer))
                                (when (fboundp 'gptel-fsm-buffer)
                                  (ignore-errors (gptel-fsm-buffer ,fsm-sym)))))))
         (ignore context)
         (condition-case err
             (if (and target-buf (buffer-live-p target-buf))
                 (with-current-buffer target-buf
                   (let* ((raw-res (progn ,@body))
                          (res (if (stringp raw-res)
                                   (macher-agent-truncate-string raw-res)
                                 raw-res)))
                     (when (and res (functionp callback))
                       (funcall callback res))
                     res))
               (let* ((raw-res (progn ,@body))
                      (res (if (stringp raw-res)
                               (macher-agent-truncate-string raw-res)
                             raw-res)))
                 (when (and res (functionp callback))
                   (funcall callback res))
                 res))
           (error
            (let ((err-msg (format "ERROR: %s" (error-message-string err))))
              (if (and target-buf (buffer-live-p target-buf))
                  (with-current-buffer target-buf
                    (when (functionp callback)
                      (funcall callback err-msg)))
                (when (functionp callback)
                  (funcall callback err-msg)))
              err-msg)))))))

;;; Stateless Provider Server-Tool Shims

(defcustom macher-agent-server-tool-backend nil
  "Backend used by stateless server-tool shims.
When nil, reuses the caller's active `gptel-backend'.  May be a backend
struct, backend name string, or symbol."
  :type '(choice (const :tag "Reuse active buffer backend" nil)
                 string
                 symbol
                 sexp)
  :group 'macher-agent)

(defcustom macher-agent-server-tool-model nil
  "Model symbol used by stateless server-tool shims.
When nil, reuses the caller's active `gptel-model'."
  :type '(choice (const :tag "Reuse active buffer model" nil)
                 symbol
                 string)
  :group 'macher-agent)

(defcustom macher-agent-server-tool-timeout 30.0
  "Timeout in seconds for stateless server-tool `gptel-request' calls.
When nil or non-positive, no timeout timer is armed."
  :type '(choice (const :tag "No timeout" nil)
                 number)
  :group 'macher-agent)

(defvar macher-agent-server-tool-request-params-function nil
  "Optional function `(SERVER-TOOLS BACKEND)' building `:request-params'.
When non-nil and no per-tool `:request-params' override is supplied,
called to construct the `gptel--request-params' plist for stateless
server-tool invocations.  When nil, falls back to
`macher-agent--server-tools-request-params'.")

(defconst macher-agent--server-tool-default-system
  "You are a stateless server-side tool runner. Use your enabled server tools to answer accurately and concisely, citing relevant sources or URLs when available."
  "Default system instruction for stateless server-tool shims.")

(defun macher-agent--resolve-server-tool-backend (explicit caller-backend)
  "Resolve backend for a server-tool shim from EXPLICIT and CALLER-BACKEND."
  (or (when explicit (macher-agent--resolve-backend explicit))
      (when macher-agent-server-tool-backend
        (macher-agent--resolve-backend macher-agent-server-tool-backend))
      caller-backend
      (default-value 'gptel-backend)))

(defun macher-agent--resolve-server-tool-model (explicit caller-model)
  "Resolve model symbol for a server-tool shim from EXPLICIT and CALLER-MODEL."
  (let ((coerce (lambda (m)
                  (cond ((symbolp m) m)
                        ((and (stringp m)
                              (not (string-empty-p (string-trim m))))
                         (intern (string-trim m)))
                        (t nil)))))
    (or (funcall coerce explicit)
        (funcall coerce macher-agent-server-tool-model)
        (funcall coerce caller-model)
        (funcall coerce (default-value 'gptel-model)))))

(defun macher-agent--resolve-server-tool-request-params (request-params server-tools backend)
  "Build `gptel--request-params' plist for SERVER-TOOLS on BACKEND.
Uses explicit REQUEST-PARAMS (a plist or function of `(SERVER-TOOLS BACKEND)'),
else `macher-agent-server-tool-request-params-function', else
`macher-agent--server-tools-request-params'."
  (cond
   ((functionp request-params)
    (funcall request-params server-tools backend))
   (request-params
    request-params)
   ((functionp macher-agent-server-tool-request-params-function)
    (funcall macher-agent-server-tool-request-params-function server-tools backend))
   (t
    (macher-agent--server-tools-request-params server-tools backend))))

(defun macher-agent-make-server-tool-args (&optional _server-tools)
  "Build generic `gptel-make-tool' `:args' specification for a server tool."
  '((:name "query"
           :type "string"
           :description "Query or request to execute via the provider server-side tool.")))

(cl-defun macher-agent-make-server-tool-function
    (server-tools &key backend model system (timeout :default)
                  prompt-fn request-params)
  "Build an async `gptel-make-tool' `:function' for provider SERVER-TOOLS.
Executes each invocation via a single stateless `gptel-request' in a
hidden ephemeral `fundamental-mode' buffer (` *macher-server-tool*')
without spawning a subagent, VFS clone, or chat history.  SERVER-TOOLS
may be nil when explicit REQUEST-PARAMS is supplied.  Optional BACKEND,
MODEL, SYSTEM, and TIMEOUT override `macher-agent-server-tool-backend',
`macher-agent-server-tool-model', the default system prompt, and
`macher-agent-server-tool-timeout'.  Optional PROMPT-FN is a function of
the tool's arguments returning a prompt string (or nil on missing input);
by default the first argument is used as a trimmed query string.
Optional REQUEST-PARAMS is a plist or function `(SERVER-TOOLS BACKEND)'
overriding `macher-agent-server-tool-request-params-function'."
  (let ((norm-tools (macher-agent--normalize-server-tool-names server-tools)))
    (unless (or norm-tools request-params)
      (error "Server tool shim requires SERVER-TOOLS or explicit :request-params"))
    (lambda (callback &rest args)
      (let* ((active-fsm (macher-agent-get-active-fsm))
             (fsm-buf (when active-fsm
                        (or (ignore-errors (plist-get (gptel-fsm-info active-fsm) :buffer))
                            (when (fboundp 'gptel-fsm-buffer)
                              (ignore-errors (gptel-fsm-buffer active-fsm))))))
             (caller-buf (if (and (bufferp fsm-buf) (buffer-live-p fsm-buf))
                             fsm-buf
                           (current-buffer)))
             (scope (macher-agent-cancel-scope-current caller-buf))
             (caller-backend (when (buffer-live-p caller-buf)
                               (with-current-buffer caller-buf
                                 (bound-and-true-p gptel-backend))))
             (caller-model (when (buffer-live-p caller-buf)
                             (with-current-buffer caller-buf
                               (bound-and-true-p gptel-model))))
             (resolved-backend (macher-agent--resolve-server-tool-backend
                                backend caller-backend))
             (resolved-model (macher-agent--resolve-server-tool-model
                              model caller-model))
             (eff-timeout (if (eq timeout :default)
                              macher-agent-server-tool-timeout
                            timeout))
             (sys (or system macher-agent--server-tool-default-system))
             (raw-prompt (if (functionp prompt-fn)
                             (apply prompt-fn args)
                           (nth 0 args)))
             (prompt (when (stringp raw-prompt)
                       (let ((trimmed (string-trim raw-prompt)))
                         (unless (string-empty-p trimmed) trimmed)))))
        (cond
         ((and scope (macher-agent-cancel-scope-aborted-p scope))
          (when (functionp callback)
            (funcall callback "ERROR: Server tool request aborted.")))
         ((null resolved-backend)
          (when (functionp callback)
            (funcall callback "ERROR: No gptel backend available for server tool execution.")))
         ((null prompt)
          (when (functionp callback)
            (funcall callback "ERROR: Server tool requires non-empty input.")))
         (t
          (let* ((req-params (macher-agent--resolve-server-tool-request-params
                              request-params norm-tools resolved-backend))
                 (tmp-buf (generate-new-buffer " *macher-server-tool*"))
                 (settled nil)
                 (timer nil)
                 (cancel-fn nil)
                 (settle
                  (lambda (result abort-req-p)
                    (unless settled
                      (setq settled t)
                      (when (timerp timer)
                        (cancel-timer timer)
                        (setq timer nil))
                      (when (and scope cancel-fn)
                        (macher-agent-cancel-scope-unregister scope cancel-fn))
                      (when (and abort-req-p (buffer-live-p tmp-buf) (fboundp 'gptel-abort))
                        (ignore-errors (gptel-abort tmp-buf)))
                      (when (buffer-live-p tmp-buf)
                        (kill-buffer tmp-buf))
                      (when (functionp callback)
                        (if (buffer-live-p caller-buf)
                            (with-current-buffer caller-buf
                              (funcall callback result))
                          (funcall callback result)))))))
            (setq cancel-fn
                  (lambda ()
                    (funcall settle "ERROR: Server tool request aborted." t)))
            (when scope
              (macher-agent-cancel-scope-register scope cancel-fn))
            (unless settled
              (condition-case err
                  (with-current-buffer tmp-buf
                    (setq-local gptel-backend resolved-backend)
                    (setq-local gptel-model resolved-model)
                    (setq-local gptel-tools nil)
                    (setq-local gptel-use-tools nil)
                    (setq-local gptel-use-context nil)
                    (setq-local gptel-track-media nil)
                    (setq-local gptel-include-reasoning nil)
                    (setq-local gptel--request-params req-params)
                    (gptel-request
                     prompt
                     :buffer tmp-buf
                     :stream nil
                     :transforms nil
                     :system sys
                     :fsm (gptel-make-fsm :handlers gptel-request--handlers)
                     :callback
                     (lambda (response info)
                       (cond
                        ((stringp response)
                         (let ((text (string-trim response)))
                           (funcall settle
                                    (if (string-empty-p text)
                                        "[Server tool returned empty response]"
                                      (macher-agent-truncate-string text))
                                    nil)))
                        ((eq response 'abort)
                         (funcall settle "ERROR: Server tool request aborted." nil))
                        ((null response)
                         (let ((status (and (macher-agent-plist-p info)
                                            (plist-get info :status))))
                           (funcall settle
                                    (format "ERROR: Server tool request failed%s."
                                            (if status (format " (%s)" status) ""))
                                    nil)))
                        (t nil)))))
                (error
                 (funcall settle
                          (format "ERROR: Server tool failed: %s"
                                  (error-message-string err))
                          t))))
            (when (and (not settled) (numberp eff-timeout) (> eff-timeout 0))
              (setq timer
                    (run-at-time
                     eff-timeout nil
                     (lambda ()
                       (funcall settle
                                (format "ERROR: Server tool timed out after %.1fs."
                                        (float eff-timeout))
                                t))))))))))))

(cl-defun macher-agent-make-server-tool
    (&key name description server-tools args (category "server")
          (include nil) backend model system (timeout :default)
          prompt-fn request-params)
  "Create and register a stateless server `gptel-tool' shim.
NAME is the tool name string.  SERVER-TOOLS is the list of provider
server tool identifiers (defaults to `(list NAME)' unless explicit
REQUEST-PARAMS is provided).  DESCRIPTION, ARGS, CATEGORY (default
\"server\"), INCLUDE (default nil), BACKEND, MODEL, SYSTEM, TIMEOUT,
PROMPT-FN, and REQUEST-PARAMS customise the generated `gptel-make-tool'
struct.  Registers the tool in `macher-agent-server-tools-registry' and
returns it."
  (cl-check-type name string)
  (let* ((norm-tools (if (or server-tools (null request-params))
                         (macher-agent--normalize-server-tool-names
                          (or server-tools (list name)))
                       nil))
         (tool-args (or args (macher-agent-make-server-tool-args norm-tools)))
         (tool-desc (or description
                        (if norm-tools
                            (format "Execute provider server-side tool(s): %s."
                                    (string-join norm-tools ", "))
                          (format "Execute provider server-side tool `%s'." name))))
         (tool-fn (macher-agent-make-server-tool-function
                   norm-tools
                   :backend backend
                   :model model
                   :system system
                   :timeout timeout
                   :prompt-fn prompt-fn
                   :request-params request-params))
         (tool (gptel-make-tool
                :name name
                :description tool-desc
                :category category
                :include include
                :args tool-args
                :async t
                :function tool-fn)))
    (when (hash-table-p macher-agent-server-tools-registry)
      (puthash name tool macher-agent-server-tools-registry))
    tool))

(defun macher-agent-resolve-server-tool (name &optional backend model registry)
  "Resolve or auto-create a Path B server `gptel-tool' shim for NAME.
When BACKEND and MODEL are nil, first looks up an existing `gptel-tool'
in REGISTRY, `macher-agent-server-tools-registry',
`macher-agent-tools-registry', or `gptel-get-tool'.  Otherwise creates a
Path B shim via `macher-agent-make-server-tool'."
  (let ((clean-name (car (macher-agent--normalize-server-tool-names name))))
    (when clean-name
      (let* ((custom-p (or backend model))
             (existing
              (unless custom-p
                (cl-find-if
                 #'macher-agent-tool-valid-p
                 (list (when (hash-table-p registry)
                         (gethash clean-name registry))
                       (when (hash-table-p macher-agent-server-tools-registry)
                         (gethash clean-name macher-agent-server-tools-registry))
                       (when (hash-table-p macher-agent-tools-registry)
                         (gethash clean-name macher-agent-tools-registry))
                       (when (fboundp 'gptel-get-tool)
                         (ignore-errors (gptel-get-tool clean-name))))))))
        (or existing
            (let ((created (macher-agent-make-server-tool
                            :name clean-name
                            :server-tools (list clean-name)
                            :backend backend
                            :model model)))
              (when (and (hash-table-p registry) (not custom-p))
                (puthash clean-name created registry))
              created))))))

(setq macher-agent-resolve-server-tool-function #'macher-agent-resolve-server-tool)

(provide 'macher-agent-tools)
;;; macher-agent-tools.el ends here
