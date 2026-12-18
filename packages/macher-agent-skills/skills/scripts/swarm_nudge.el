;;; swarm_nudge.el --- Adaptive swarm member nudging and steering tool -*- lexical-binding: t; -*-

(require 'macher-agent-core)
(require 'macher-agent-orchestration)

(setq macher-agent-swarm-nudge-tool
      (gptel-make-tool
       :name "swarm_nudge"
       :description "Nudge or steer a live swarm member buffer. Picks send_message when target is WAITING_FOR_MSG, queues a gptel steering message when target has any live FSM, or triggers a follow-up macher-agent-send ONLY when target has an active task-id and is IDLE_NOT_SUBMITTED."
       :category "collaboration"
       :include nil
       :args '((:name "buffer_name"
                :type "string"
                :description "Exact buffer name of the swarm member to nudge.")
               (:name "message"
                :type "string"
                :description "Clear corrective instruction, wakeup note, or steering message."))
       :async t
       :function (lambda (callback buffer-name message)
                   (let ((thunk (funcall (get 'macher-agent-swarm-nudge-tool 'ptc-function)
                                         buffer-name message)))
                     (funcall thunk callback)))))

(put 'macher-agent-swarm-nudge-tool 'ptc-function
     (lambda (buffer-name message &optional context _root)
       (let* ((ctx (or (when (macher-agent-valid-context-p context) context)
                       (macher-agent-resolve-context (current-buffer))))
              (actual-name (or (ignore-errors (macher-agent-resolve-buffer-name buffer-name))
                               buffer-name))
              (target-buf (or (get-buffer buffer-name) (get-buffer actual-name))))
         (lambda (resolve)
           (cond
            ((not (and target-buf (buffer-live-p target-buf)))
             (funcall resolve (format "SKIPPED: Buffer '%s' is not live." buffer-name)))
            ((with-current-buffer target-buf
               (or (memq (macher-agent-unit-state-of target-buf) '(idle disposed))
                   (bound-and-true-p macher-agent-turn-submission-delivered)
                   (null (bound-and-true-p macher-agent-current-task-id))))
             (funcall resolve (format "SKIPPED: Buffer '%s' has no active delegated task (already submitted or unassigned)."
                                      (buffer-name target-buf))))
            (t
             (let* ((bname (buffer-name target-buf))
                    (status (macher-agent-trigger-buffer
                             target-buf message
                             :auto-send t
                             :when-busy 'steer
                             :steer-prefix "[MONITOR STEERING]: "
                             :sender-label (buffer-name (current-buffer))
                             :context ctx
                             :defer-send nil
                             :allow-idle-subagent t)))
               (funcall resolve
                        (pcase status
                          (:woke-waiter
                           (format "DELIVERED via send_message (woke WAITING_FOR_MSG) to %s." bname))
                          (:steered-fsm
                           (format "DELIVERED via gptel steering (queued on live FSM) to %s." bname))
                          (:prompt-sent
                           (format "DELIVERED via follow-up macher-agent-send (resumed IDLE_NOT_SUBMITTED) to %s." bname))
                          (_
                           (format "SKIPPED: Could not deliver nudge to %s (status=%s)." bname status)))))))))))
