;;; read_buffer_in_workspace.el --- Read buffer in workspace tool -*- lexical-binding: t; -*-

(require 'subr-x)

(declare-function eshell-head-process "esh-proc" ())
(declare-function macher-agent-eshell--prompt-ready-p "eshell_command" (last-line initial-prompt))
(declare-function macher-agent-eshell--last-line "eshell_command" (buf))

(defvar macher-agent-read-buffer-in-workspace-tool nil
  "GPTel tool for reading scoped workspace buffers.")

(defconst macher-agent-read-buffer-default-tail-lines 200
  "Default tail line cap when reading a large buffer with omitted offset and limit.")

(defun macher-agent-read-buffer--slice (actual-name content offset limit show-nums)
  "Read bounded slice from CONTENT for ACTUAL-NAME, capping unbounded large reads."
  (let* ((offset-omitted (not (numberp offset)))
         (limit-omitted (not (numberp limit)))
         (total-lines (length (split-string (or content "") "\n"))))
    (if (and offset-omitted limit-omitted (> total-lines macher-agent-read-buffer-default-tail-lines))
        (let* ((tail macher-agent-read-buffer-default-tail-lines)
               (start-line (max 1 (1+ (- total-lines tail))))
               (sliced (funcall (symbol-function 'macher-agent-vfs-read-string)
                                (- tail) 0 content show-nums)))
          (format "[Buffer '%s' has %d lines; showing last %d lines (%d-%d). Pass explicit offset/limit to read other ranges.]\n%s"
                  actual-name total-lines tail start-line total-lines sliced))
      (let ((parsed-offset (if (numberp offset) (round offset) 1))
            (parsed-limit (if (numberp limit) (round limit) 0)))
        (funcall (symbol-function 'macher-agent-vfs-read-string)
                 parsed-offset parsed-limit content show-nums)))))

(defun macher-agent-read-buffer--search-start (live-buf offset init-end)
  "Compute buffer position to begin searching for `wait_for_regex' in LIVE-BUF."
  (with-current-buffer live-buf
    (if (and (numberp offset) (> (round offset) 0))
        (save-excursion
          (goto-char (point-min))
          (forward-line (1- (round offset)))
          (point))
      init-end)))

(defun macher-agent-read-buffer--wait-done-p (live-buf init-end offset wait-for-regex now last-change-time)
  "Return non-nil when LIVE-BUF satisfies optional wait condition."
  (with-current-buffer live-buf
    (let* ((cur-end (point-max))
           (quiet-for (- now last-change-time)))
      (cond
       ((and (stringp wait-for-regex) (not (string-empty-p wait-for-regex)))
        (let ((spos (macher-agent-read-buffer--search-start live-buf offset init-end)))
          (save-excursion
            (goto-char (min spos cur-end))
            (and (re-search-forward wait-for-regex nil t)
                 (>= quiet-for 0.1)))))
       ((derived-mode-p 'eshell-mode)
        (let* ((proc (or (and (fboundp 'eshell-head-process) (eshell-head-process))
                         (get-buffer-process live-buf)))
               (proc-running (and proc (eq (process-status proc) 'run))))
          (and (> cur-end init-end)
               (or (and (not proc-running) (>= quiet-for 0.05))
                   (if (and (fboundp 'macher-agent-eshell--prompt-ready-p)
                            (fboundp 'macher-agent-eshell--last-line))
                       (and (>= quiet-for 0.35)
                            (macher-agent-eshell--prompt-ready-p
                             (macher-agent-eshell--last-line live-buf) nil))
                     (>= quiet-for 0.5))))))
       (t
        (and (> cur-end init-end)
             (>= quiet-for 0.35)))))))

(setq macher-agent-read-buffer-in-workspace-tool
      (gptel-make-tool
       :name "read_buffer_in_workspace"
       :description "Read the contents of a scoped buffer with optional line slicing and bounded waiting.

- Supports positive 1-based `offset` as well as negative `offset` (counting backwards from the end of the buffer, for example `-80` reads the last 80 lines).
- When both `offset` and `limit` are omitted on a buffer longer than 200 lines, automatically returns the last 200 lines with a header reporting total line count to avoid over-reading large scrollback buffers.
- Optional `wait_seconds` (and `wait_for_regex`) lets you wait briefly for new output in a live buffer such as `*eshell*` before reading."
       :category "perception"
       :args '((:name "buffer_name"
                      :type "string"
                      :description "The name of the buffer to read.")
               (:name "offset"
                      :type "number"
                      :optional t
                      :description "Line number to start reading from (1-based). Negative values count backwards from the end of the buffer (for example `-80` starts 80 lines before the end).")
               (:name "limit"
                      :type "number"
                      :optional t
                      :description "Number of lines to read from the start position. Negative values compute `(total_lines + limit)`.")
               (:name "show_line_numbers"
                      :type "boolean"
                      :optional t
                      :description "Include 1-based line numbers in output (`cat -n` style).")
               (:name "wait_seconds"
                      :type "number"
                      :optional t
                      :description "Optional maximum seconds to wait (up to 60) for new output in a live buffer before reading.")
               (:name "wait_for_regex"
                      :type "string"
                      :optional t
                      :description "Optional Emacs regexp to wait for in the buffer when `wait_seconds` is positive."))
       :async t
       :function (macher-agent-with-presentation-context (buffer-name offset limit show-line-numbers wait-seconds wait-for-regex)
                   (let ((native-fn (get 'macher-agent-read-buffer-in-workspace-tool 'ptc-function)))
                     (funcall native-fn buffer-name offset limit show-line-numbers context wait-seconds wait-for-regex callback)
                     nil))))

(put 'macher-agent-read-buffer-in-workspace-tool 'ptc-function
     (lambda (buffer-name &optional offset limit show-line-numbers context wait-seconds wait-for-regex callback)
       (unless (and (fboundp 'macher-agent-vfs-ensure-access)
                    (fboundp 'macher-agent-vfs-read-context-file)
                    (fboundp 'macher-agent-vfs-read-string))
         (error "Macher-Agent VFS plugin (`macher-agent-vfs') is not loaded"))
       (let* ((fsm (macher-agent-get-active-fsm))
              (ctx (or (when context (macher-agent-resolve-context context))
                       (and fsm (macher-agent-gptel-context-from-fsm fsm))
                       (macher-agent-resolve-context (current-buffer))
                       (macher-agent-resolve-context nil)))
              (actual-name (macher-agent-resolve-buffer-name buffer-name))
              (live-buf (get-buffer actual-name))
              (target-path (or (and live-buf (buffer-file-name live-buf)) actual-name))
              (show-nums (and show-line-numbers (not (eq show-line-numbers :json-false))))
              (eff-wait (if (numberp wait-seconds)
                            (max 0.0 (min 60.0 (float wait-seconds)))
                          0.0))
              (read-now-fn
               (lambda ()
                 (let ((content
                        (if (macher-agent-valid-context-p ctx)
                            (funcall (symbol-function 'macher-agent-vfs-read-context-file)
                                     ctx target-path)
                          (or (funcall (symbol-function 'macher-agent-vfs-read-content-from-disk-or-buffer)
                                       target-path)
                              ""))))
                   (macher-agent-read-buffer--slice actual-name content offset limit show-nums)))))
         (when (macher-agent-valid-context-p ctx)
           (funcall (symbol-function 'macher-agent-vfs-ensure-access) ctx actual-name))
         (if (and (> eff-wait 0.0) (buffer-live-p live-buf))
             (let* ((start-time (float-time))
                    (init-end (with-current-buffer live-buf (point-max)))
                    (last-end init-end)
                    (last-change-time start-time))
               (if (functionp callback)
                   (let ((caller-buf (current-buffer))
                         (timer nil))
                     (setq timer
                           (run-with-timer
                            0.05 0.05
                            (lambda ()
                              (condition-case err
                                  (let* ((now (float-time))
                                         (alive (buffer-live-p live-buf))
                                         (cur-end (if alive (with-current-buffer live-buf (point-max)) init-end)))
                                    (when (/= cur-end last-end)
                                      (setq last-end cur-end)
                                      (setq last-change-time now))
                                    (when (or (not alive)
                                              (macher-agent-read-buffer--wait-done-p
                                               live-buf init-end offset wait-for-regex now last-change-time)
                                              (>= (- now start-time) eff-wait))
                                      (when (timerp timer) (cancel-timer timer))
                                      (let ((res (funcall read-now-fn)))
                                        (if (buffer-live-p caller-buf)
                                            (with-current-buffer caller-buf (funcall callback res))
                                          (funcall callback res)))))
                                (error
                                 (when (timerp timer) (cancel-timer timer))
                                 (let ((err-msg (format "ERROR: %s" (error-message-string err))))
                                   (if (buffer-live-p caller-buf)
                                       (with-current-buffer caller-buf (funcall callback err-msg))
                                     (funcall callback err-msg))))))))
                     nil)
                 (let ((done nil))
                   (while (and (not done)
                               (buffer-live-p live-buf)
                               (< (- (float-time) start-time) eff-wait))
                     (accept-process-output nil 0.05)
                     (when (buffer-live-p live-buf)
                       (let* ((now (float-time))
                              (cur-end (with-current-buffer live-buf (point-max))))
                         (when (/= cur-end last-end)
                           (setq last-end cur-end)
                           (setq last-change-time now))
                         (when (macher-agent-read-buffer--wait-done-p
                                live-buf init-end offset wait-for-regex now last-change-time)
                           (setq done t)))))
                   (funcall read-now-fn))))
           (let ((res (funcall read-now-fn)))
             (when (functionp callback) (funcall callback res))
             res)))))
