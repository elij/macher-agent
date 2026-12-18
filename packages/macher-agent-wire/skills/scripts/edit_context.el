;;; edit_context.el --- Edit conversation wire context tool -*- lexical-binding: t; -*-

(setq macher-agent-edit-context-tool
      (gptel-make-tool
       :name "edit_context"
       :description "Prune, compact, or replace completed turns in the current conversation context upon turn completion. Partial edits (`drop_turns', `drop_tool_steps', `compact_turns', `drop_current_tool_steps') update only the shadow wire buffer and Zero-Mem graph without mutating the user-facing display buffer; `replace_all' replaces both the shadow wire buffer and the user-facing chat buffer (falling back to shadow-wire-only if read-only) and resets Zero-Mem. Pruned and replaced turns are removed everywhere including Zero-Mem; call `inspect_context' first to view valid turn IDs."
       :category "execution"
       :include nil
       :args '((:name "drop_turns"
                      :type "array"
                      :optional t
                      :items (:type "integer")
                      :description "Optional array of completed integer turn IDs to remove completely. Non-existent IDs are skipped when at least one valid edit applies; untouched standalone gap spans do not block partial edits.")
               (:name "drop_tool_steps"
                      :type "array"
                      :optional t
                      :items (:type "integer")
                      :description "Optional array of completed integer turn IDs whose verbose tool-step trace should be removed while preserving user prompt and final assistant reply (turns with tool steps but no final reply have their tool trace replaced with a compact placeholder). Turns without tool steps are skipped when at least one valid edit applies.")
               (:name "compact_turns"
                      :type "object"
                      :optional t
                      :description "Optional object (:from_turn N :to_turn M :summary \"...\") replacing a contiguous range of completed turns (including any interleaved gap spans) with a single User/Assistant summary pair.")
               (:name "replace_all"
                      :type "string"
                      :optional t
                      :description "Optional distilled summary string replacing ALL turns in both the shadow wire buffer and the user-facing chat buffer (falling back to shadow-wire-only when the chat buffer is read-only) so saved session files persist the compacted state. Cannot be combined with partial edits.")
               (:name "drop_current_tool_steps"
                      :type "boolean"
                      :optional t
                      :description "Optional boolean; when non-nil, also prune the current turn's tool-step trace upon turn completion while preserving its user prompt and final assistant reply (or replacing with a compact placeholder if no final reply exists). Cannot be combined with replace_all."))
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
