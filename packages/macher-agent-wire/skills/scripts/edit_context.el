;;; edit_context.el --- Edit conversation wire context tool -*- lexical-binding: t; -*-

(setq macher-agent-edit-context-tool
      (gptel-make-tool
       :name "edit_context"
       :description "Prune, compact, or replace completed turns in the current conversation context (reflected in the wire buffer, user-facing buffer, and Zero-Mem graph upon turn completion). Call `inspect_context' first to view valid turn IDs."
       :category "execution"
       :include nil
       :args '((:name "drop_turns"
                      :type "array"
                      :optional t
                      :items (:type "integer")
                      :description "Optional array of completed integer turn IDs to remove completely.")
               (:name "drop_tool_steps"
                      :type "array"
                      :optional t
                      :items (:type "integer")
                      :description "Optional array of completed integer turn IDs whose verbose tool-step trace should be removed while preserving user prompt and final assistant reply.")
               (:name "compact_turns"
                      :type "object"
                      :optional t
                      :description "Optional object (:from_turn N :to_turn M :summary \"...\") replacing a contiguous range of completed turns with a single User/Assistant summary pair.")
               (:name "replace_all"
                      :type "string"
                      :optional t
                      :description "Optional distilled summary string replacing ALL turns in the buffer (similar to replace_own_buffer). Cannot be combined with partial edits.")
               (:name "drop_current_tool_steps"
                      :type "boolean"
                      :optional t
                      :description "Optional boolean; when non-nil, also prune the current turn's tool-step trace upon turn completion while preserving its user prompt and final assistant reply. Cannot be combined with replace_all."))
       :async t
       :function (macher-agent-with-presentation-context (&optional drop-turns drop-tool-steps compact-turns replace-all drop-current-tool-steps)
                   (unless (fboundp 'macher-agent-wire-stage-context-edit)
                     (error "Macher-Agent Wire plugin (`macher-agent-wire') is not loaded"))
                   (let ((target-buf (or (when (macher-agent-valid-context-p context)
                                           (let ((ob (macher-agent-context-owner-buffer context)))
                                             (when (and (bufferp ob) (buffer-live-p ob)) ob)))
                                         (current-buffer))))
                     (funcall (symbol-function 'macher-agent-wire-stage-context-edit)
                              target-buf drop-turns drop-tool-steps compact-turns replace-all drop-current-tool-steps)))))
