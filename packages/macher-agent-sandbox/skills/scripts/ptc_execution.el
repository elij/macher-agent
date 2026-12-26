;;; ptc_execution.el --- Programmatic tool calling execution tool -*- lexical-binding: t; -*-

(setq macher-agent-ptc-execution-tool
      (gptel-make-tool
       :name "ptc_execution"
       :description "Execute an Emacs Lisp orchestration script."
       :category "execution"
       :include nil
       :args '((:name "script" :type "string" :description "The Emacs Lisp script to execute."))
       :async t
       :function (lambda (callback script)
                   (unless (fboundp 'macher-agent-sandbox-execute-ptc-script)
                     (error "Macher-Agent Sandbox plugin (`macher-agent-sandbox') is not loaded"))
                   (let ((trimmed (when (stringp script) (string-trim script))))
                     (if (or (not (stringp script))
                             (string-empty-p trimmed)
                             (member trimmed '("nil" "()" "'nil" "'()")))
                         (funcall callback
                                  "ERROR: Empty or no-op ptc_execution script. Do not call ptc_execution when no tool action is needed; reply directly in plain text instead.")
                       (let* ((fsm (macher-agent-get-active-fsm))
                              (info (when fsm (ignore-errors (gptel-fsm-info fsm))))
                              (primitives (when info (plist-get info :ptc-primitives)))
                              (ptc-tools (when info (plist-get info :ptc-tools)))
                              (origin-buf (or (when info (plist-get info :buffer))
                                              (current-buffer)))
                              (ctx (or (macher-agent-resolve-context origin-buf)
                                       (bound-and-true-p macher-agent-persistent-context)))
                              (target-buf (or (when (and (bufferp origin-buf) (buffer-live-p origin-buf))
                                                origin-buf)
                                              (when (macher-agent-valid-context-p ctx)
                                                (let ((ob (macher-agent-context-owner-buffer ctx)))
                                                  (when (and (bufferp ob) (buffer-live-p ob)) ob)))
                                              (current-buffer)))
                              (unit-scope (macher-agent-cancel-scope-ensure target-buf fsm))
                              (delivered nil)
                              (aborted nil)
                              (cancel-fn nil)
                              (cancel-entry
                               (lambda ()
                                 (setq delivered t
                                       aborted t)
                                 (when (functionp cancel-fn)
                                   (funcall cancel-fn))))
                              (deliver-to-gptel
                               (lambda (str-out)
                                 (unless delivered
                                   (setq delivered t)
                                   (macher-agent-cancel-scope-unregister unit-scope cancel-entry)
                                   (let ((bounded (if (stringp str-out)
                                                      (macher-agent-truncate-string str-out)
                                                    str-out)))
                                     (if (buffer-live-p target-buf)
                                         (with-current-buffer target-buf
                                           (funcall callback bounded))
                                       (funcall callback bounded)))))))
                         (macher-agent-cancel-scope-register unit-scope cancel-entry)
                         (let ((started-ok nil))
                           (unwind-protect
                               (progn
                                 (setq cancel-fn
                                       (funcall (symbol-function 'macher-agent-sandbox-execute-ptc-script)
                                                script
                                                ctx
                                                target-buf
                                                (lambda (res)
                                                  (let ((print-circle t))
                                                    (funcall deliver-to-gptel
                                                             (cond
                                                              ((stringp res) res)
                                                              ((null res) "nil")
                                                              ((and (listp res) (cl-every #'stringp res))
                                                               (string-join res "\n\n"))
                                                              ((vectorp res)
                                                               (string-join (mapcar (lambda (x) (format "%s" x)) (append res nil)) "\n\n"))
                                                              (t (prin1-to-string res))))))
                                                (lambda (err)
                                                  (let ((print-circle t))
                                                    (funcall deliver-to-gptel
                                                             (cond
                                                              ((stringp err) (format "ERROR: %s" err))
                                                              ((and (listp err) (plist-get err :error))
                                                               (format "ERROR: %s" (plist-get err :error)))
                                                              (t (format "ERROR: %S" err))))))
                                                primitives
                                                ptc-tools))
                                 (setq started-ok t)
                                 (when (and aborted (functionp cancel-fn))
                                   (funcall cancel-fn)))
                             (unless started-ok
                               (macher-agent-cancel-scope-unregister unit-scope cancel-entry))))))))))
