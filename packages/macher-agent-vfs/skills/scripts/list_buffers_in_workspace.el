;;; list_buffers_in_workspace.el --- List buffers in workspace -*- lexical-binding: t; -*-

(setq macher-agent-list-buffers-in-workspace-tool
      (gptel-make-tool
       :name "list_buffers_in_workspace"
       :description "List non-file-backed Emacs buffers explicitly scoped to this session (for example `*scratch*' or `*eshell*'). Do NOT use to list workspace files on disk; use `list_directory_in_workspace' instead."
       :category "perception"
       :args nil
       :async t
       :function (macher-agent-with-presentation-context ()
                   (let* ((native-fn (get 'macher-agent-list-buffers-in-workspace-tool 'ptc-function))
                          (active-buffers (funcall native-fn context)))
                     (if active-buffers
                         (mapconcat #'identity active-buffers "\n")
                       "No buffers are currently in your scope.")))))

(put 'macher-agent-list-buffers-in-workspace-tool 'ptc-function
     (lambda (&optional context)
       (unless (and (fboundp 'macher-agent-vfs-scoped-buffers)
                    (fboundp 'macher-agent-vfs-buffer-entries))
         (error "Macher-Agent VFS plugin (`macher-agent-vfs') is not loaded"))
       (let ((ctx (or (macher-agent-resolve-context context)
                      (macher-agent-resolve-context (current-buffer))
                      (macher-agent-resolve-context nil))))
         (when (macher-agent-valid-context-p ctx)
           (let* ((scoped-ht (funcall (symbol-function 'macher-agent-vfs-scoped-buffers) ctx))
                  (buf-entries (funcall (symbol-function 'macher-agent-vfs-buffer-entries) ctx))
                  acc)
             (when (hash-table-p scoped-ht)
               (maphash (lambda (k _v)
                          (unless (member k acc)
                            (push k acc)))
                        scoped-ht))
             (dolist (entry buf-entries)
               (when-let* ((k (macher-agent-vfs-entry-path entry)))
                 (unless (member k acc)
                   (push k acc))))
             (nreverse acc))))))
