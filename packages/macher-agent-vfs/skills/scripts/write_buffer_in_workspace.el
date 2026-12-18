;;; write_buffer_in_workspace.el --- Write buffer in workspace tool -*- lexical-binding: t; -*-

(setq macher-agent-write-buffer-in-workspace-tool
      (gptel-make-tool
       :name "write_buffer_in_workspace"
       :description "Stage new content in VFS for a non-file-backed Emacs buffer (for example `*scratch*' or a new virtual scratch buffer). Does NOT create or mutate a live Emacs buffer until the user applies the patch. Do NOT use for workspace files on disk; use `write_file_in_workspace' instead."
       :category "execution"
       :args '((:name "buffer_name" :type "string" :description "The name of the target non-file-backed Emacs buffer (not a file path)")
               (:name "content" :type "string" :description "The proposed new content to stage in VFS for the buffer"))
       :async t
       :function (macher-agent-with-presentation-context (buffer-name content)
                   (let* ((native-fn (get 'macher-agent-write-buffer-in-workspace-tool 'ptc-function))
                          (res (funcall native-fn buffer-name content context)))
                     (format "SUCCESS: Virtual edit recorded for buffer '%s'. A patch will be generated at the end of the turn."
                             (cdr (assoc 'buffer res)))))))

(put 'macher-agent-write-buffer-in-workspace-tool 'ptc-function
     (lambda (buffer-name content &optional context)
       (unless (and (fboundp 'macher-agent-vfs-normalize-path-key)
                    (fboundp 'macher-agent-vfs-scoped-buffers)
                    (fboundp 'macher-agent-vfs-update-context-file))
         (error "Macher-Agent VFS plugin (`macher-agent-vfs') is not loaded"))
       (let* ((ctx (or (macher-agent-resolve-context context)
                       (macher-agent-resolve-context (current-buffer))
                       (macher-agent-resolve-context nil)))
              (ws-root (if (macher-agent-valid-context-p ctx)
                           (macher-agent-context-project-root ctx)
                         default-directory))
              (actual-name (macher-agent-resolve-buffer-name buffer-name))
              (scoped-ht (when (macher-agent-valid-context-p ctx)
                           (funcall (symbol-function 'macher-agent-vfs-scoped-buffers) ctx)))
              (already-scoped (or (and (hash-table-p scoped-ht) (gethash actual-name scoped-ht))
                                  (and (macher-agent-valid-context-p ctx)
                                       (fboundp 'macher-agent-vfs-buffer-entry)
                                       (funcall (symbol-function 'macher-agent-vfs-buffer-entry)
                                                ctx actual-name))))
              (live-buf (get-buffer actual-name))
              (is-disk-file (or (and live-buf (buffer-file-name live-buf))
                                (file-exists-p actual-name)
                                (file-exists-p (expand-file-name actual-name ws-root)))))
         (when (and (not already-scoped)
                    (not (and live-buf (null (buffer-file-name live-buf))))
                    (string-match-p "/" actual-name))
           (error "INVALID BUFFER NAME: '%s' looks like a workspace file path. Use `write_file_in_workspace' for files on disk; `write_buffer_in_workspace' is only for non-file-backed Emacs buffers" actual-name))
         (when (macher-agent-valid-context-p ctx)
           (when (and (not is-disk-file) (hash-table-p scoped-ht))
             (puthash actual-name t scoped-ht))
           (let ((norm-key (if (not is-disk-file)
                               actual-name
                             (funcall (symbol-function 'macher-agent-vfs-normalize-path-key)
                                      actual-name ctx))))
             (funcall (symbol-function 'macher-agent-vfs-update-context-file)
                      ctx norm-key content)))
         `((status . "success") (buffer . ,actual-name)))))
