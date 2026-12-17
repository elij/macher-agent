;;; wait_for_vfs_semaphore.el --- Asynchronous VFS semaphore tool -*- lexical-binding: t; -*-

(setq macher-agent-wait-for-vfs-semaphore-tool
      (gptel-make-tool
       :name "wait_for_vfs_semaphore"
       :description "Suspends the agent until the specified file or buffer is created or modified."
       :category "event"
       :args '((:name "path" :type "string" :description "File path or buffer name to monitor"))
       :async t
       :function (lambda (callback path)
                   (let ((thunk (funcall (get 'macher-agent-wait-for-vfs-semaphore-tool 'ptc-function)
                                         path)))
                     (funcall thunk callback)))))

(put 'macher-agent-wait-for-vfs-semaphore-tool 'ptc-function
     (lambda (path &optional context)
       (let* ((fsm (macher-agent-get-active-fsm))
              (ctx (or (when context (macher-agent-resolve-context context))
                       (and fsm (macher-agent-gptel-context-from-fsm fsm))
                       (macher-agent-resolve-context (current-buffer))))
              (actor-id (or (when (macher-agent-valid-context-p ctx)
                              (when-let* ((ob (macher-agent-context-owner-buffer ctx)))
                                (when (buffer-live-p ob) (buffer-name ob))))
                            (buffer-name (current-buffer)))))
         (lambda (resolve-fn)
           (unless (fboundp 'macher-agent-locks-watch-path)
             (error "Macher-Agent VFS locks (`macher-agent-locks') is not loaded"))
           (let* ((effective-root (when (macher-agent-valid-context-p ctx)
                                    (macher-agent-context-project-root ctx)))
                  (norm-path (when (and (macher-agent-valid-context-p ctx)
                                        (fboundp 'macher-agent-vfs-normalize-path-key))
                               (ignore-errors
                                 (funcall (symbol-function 'macher-agent-vfs-normalize-path-key)
                                          path ctx))))
                  (keys (delete-dups
                         (delq nil
                               (list path
                                     norm-path
                                     (when effective-root
                                       (expand-file-name path effective-root))))))
                  (cb-fn (lambda (result)
                           (when (functionp resolve-fn)
                             (funcall resolve-fn
                                      (format "SYSTEM: Semaphore unlocked! Target resource was modified.\n\n=== NEW CONTENT ===\n%s"
                                              result))))))
             (when (macher-agent-valid-context-p ctx)
               (setf (macher-agent-session-state (macher-agent-context-session ctx)) :waiting))
             (funcall (symbol-function 'macher-agent-locks-watch-path)
                      keys actor-id cb-fn))))))
