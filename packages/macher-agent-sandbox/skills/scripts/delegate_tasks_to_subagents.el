;;; delegate_tasks_to_subagents.el --- Delegate tasks to subagents tool -*- lexical-binding: t; -*-

(setq macher-agent-delegate-tasks-to-subagents-tool
      (gptel-make-tool
       :name "delegate_tasks_to_subagents"
       :description "Spawn or address one or more sub-agents concurrently and await their aggregated results. At most one batch may execute per caller at a time. Batches finishing within 10 seconds return inline; longer batches return an [ASYNC HANDOFF] notice so you can do independent work or reply briefly in plain text and stop without polling, and their full aggregated results are pushed automatically on completion."
       :category "orchestration"
       :args '((:name "tasks"
                      :type "array"
                      :description "A vector of task plists containing buffer_name, presets, and instructions."
                      :items (:type "object"
                                    :properties (:buffer_name (:type "string"
                                                                     :description "The name of the target sub-agent buffer.")
                                                              :presets (:type "array"
                                                                              :items (:type "string")
                                                                              :description "Vector of skill or preset names to equip the sub-agent. If omitted or nil, the sub-agent receives ONLY the parent buffer's baseline tools (no extra file, toolchain, send_message, or wait_for_message tools).")
                                                              :instructions (:type "string"
                                                                                   :description "The task instructions to send to the sub-agent.")
                                                              :lifetime (:type "string"
                                                                               :enum ["task" "parent-turn"]
                                                                               :description "Sub-agent lifetime: \"task\" (default, one-shot and closed after this task) or \"parent-turn\" (sticky/reusable across multiple calls in this workflow with preserved conversation and VFS, closed automatically when the parent finishes)."))
                                    :required ["buffer_name" "instructions"])))
       :async t
       :function (lambda (callback tasks)
                   (let ((thunk (funcall (get 'macher-agent-delegate-tasks-to-subagents-tool 'ptc-function)
                                         tasks)))
                     (funcall thunk
                              (lambda (res)
                                (funcall callback
                                         (if (sequencep res)
                                             (if (stringp res)
                                                 res
                                               (string-join (append res nil) "\n\n"))
                                           (format "%s" res)))))))))

(put 'macher-agent-delegate-tasks-to-subagents-tool 'ptc-function
     (lambda (tasks &optional context)
       (let ((in-ptc (bound-and-true-p macher-agent-sandbox-active-ptc-execution)))
         (lambda (resolve-fn)
           (macher-agent-delegate-tasks
            tasks
            (if in-ptc
                (lambda (res)
                  (funcall resolve-fn (if (listp res) res (list (format "%s" res)))))
              resolve-fn)
            context in-ptc)))))
