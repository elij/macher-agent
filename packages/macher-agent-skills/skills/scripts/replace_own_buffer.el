;;; replace_own_buffer.el --- Replace current buffer content tool -*- lexical-binding: t; -*-

(setq macher-agent-replace-own-buffer-tool
      (gptel-make-tool
       :name "replace_own_buffer"
       :description "Replace the contents of the agent's current buffer."
       :category "execution"
       :include nil
       :args '((:name "content"
                      :type "string"
                      :description "The new content to insert into the buffer"))
       :async t
       :function (macher-agent-with-presentation-context (content)
                   (let ((target-buf (current-buffer))
                         (new-content (or content "")))
                     (letrec ((hook-fn
                               (lambda (_beg _end)
                                 (when (buffer-live-p target-buf)
                                   (with-current-buffer target-buf
                                     (remove-hook 'gptel-post-response-functions hook-fn t)
                                     (let ((inhibit-read-only t))
                                       (erase-buffer)
                                       (set (make-local-variable 'gptel--bounds) nil)
                                       (when (fboundp 'macher-agent-wire-clear-buffer)
                                         (funcall 'macher-agent-wire-clear-buffer target-buf))
                                       (insert new-content)
                                       (when (fboundp 'gptel-prompt-prefix-string)
                                         (insert "\n\n" (gptel-prompt-prefix-string)))
                                       (goto-char (point-max))))))))
                       (with-current-buffer target-buf
                         (add-hook 'gptel-post-response-functions hook-fn t t))
                       (when-let* ((fsm (macher-agent-get-active-fsm))
                                   ((fboundp 'gptel-fsm-state))
                                   ((memq (gptel-fsm-state fsm) '(TOOL TPRE)))
                                   ((fboundp 'gptel-fsm-info))
                                   (info (ignore-errors (gptel-fsm-info fsm)))
                                   ((macher-agent-plist-p info))
                                   ((eq (plist-get info :buffer) target-buf))
                                   ((fboundp 'gptel-fsm-table))
                                   (orig-table (gptel-fsm-table fsm))
                                   (tret-cell (assq 'TRET orig-table)))
                         (unless (plist-get info :macher-agent-replace-own-buffer-done)
                           (let* ((tret-edges (copy-alist (cdr tret-cell)))
                                  (err-edge (rassq 'ERRS tret-edges))
                                  (rest-edges (if err-edge (remq err-edge tret-edges) tret-edges))
                                  (done-pred (lambda (inf)
                                               (when (plist-get inf :macher-agent-replace-own-buffer-done)
                                                 (plist-put inf :tool-use nil)
                                                 (plist-put inf :tool-result nil)
                                                 t)))
                                  (new-edges (if err-edge
                                                 (cons err-edge (cons (cons done-pred 'DONE) rest-edges))
                                               (cons (cons done-pred 'DONE) rest-edges)))
                                  (new-table (copy-alist orig-table))
                                  (new-info (plist-put (copy-sequence info)
                                                       :macher-agent-replace-own-buffer-done t)))
                             (setf (alist-get 'TRET new-table) new-edges)
                             (setf (gptel-fsm-table fsm) new-table)
                             (when (fboundp 'macher-agent-set-fsm-info)
                               (macher-agent-set-fsm-info fsm new-info))
                             (setf (gptel-fsm-info fsm) new-info))))
                       (format "SUCCESS: Buffer '%s' scheduled for replacement upon turn completion."
                               (buffer-name target-buf)))))))
