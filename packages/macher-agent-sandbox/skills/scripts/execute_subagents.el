;;; execute_subagents.el --- Fire-and-forget background subagents tool -*- lexical-binding: t; -*-

(setq macher-agent-execute-subagents-tool
      (gptel-make-tool
       :name "execute_subagents"
       :description "Launch one or more independent fire-and-forget background sub-agents without waiting for results or pushing completions back to the caller. Use this only for detached background work you do not need to await; use `delegate_tasks_to_subagents' whenever you need results returned or pushed back."
       :category "orchestration"
       :args '((:name "tasks"
                      :type "array"
                      :description "A vector of independent background task plists."
                      :items (:type "object"
                                    :properties (:buffer_name (:type "string"
                                                                     :description "The name of the target sub-agent buffer.")
                                                              :presets (:type "array"
                                                                              :items (:type "string")
                                                                              :description "Optional vector of skill or preset names to equip the sub-agent.")
                                                              :instructions (:type "string"
                                                                                   :description "The task instructions to send to the sub-agent.")
                                                              :lifetime (:type "string"
                                                                               :enum ["task" "parent-turn"]
                                                                               :description "Sub-agent lifetime: \"task\" (default, runs independently to completion and closes itself afterward) or \"parent-turn\" (reusable while the parent turn is active and closed when the parent finishes)."))
                                    :required ["buffer_name" "instructions"])))
       :async t
       :function (lambda (callback tasks)
                   (let ((thunk (funcall (get 'macher-agent-execute-subagents-tool 'ptc-function)
                                         tasks)))
                     (funcall thunk
                              (lambda (res)
                                (funcall callback
                                         (if (sequencep res)
                                             (if (stringp res)
                                                 res
                                               (string-join (append res nil) "\n\n"))
                                           (format "%s" res)))))))))

(put 'macher-agent-execute-subagents-tool 'ptc-function
     (lambda (tasks &optional context)
       (let ((in-ptc (bound-and-true-p macher-agent-sandbox-active-ptc-execution)))
         (lambda (resolve-fn)
           (macher-agent-execute-background-subagents
            tasks
            (if in-ptc
                (lambda (res)
                  (funcall resolve-fn (if (listp res) res (list (format "%s" res)))))
              resolve-fn)
            context in-ptc)))))
