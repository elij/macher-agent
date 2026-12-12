;;; inspect_context.el --- Inspect conversation wire context tool -*- lexical-binding: t; -*-

(setq macher-agent-inspect-context-tool
      (gptel-make-tool
       :name "inspect_context"
       :description "Inspect completed turns in the current conversation context (turn IDs, sizes, tool-step sizes, previews, and budget usage). Use before calling `edit_context'."
       :category "perception"
       :include nil
       :args nil
       :async t
       :function (macher-agent-with-presentation-context ()
                   (unless (fboundp 'macher-agent-wire-inspect-context)
                     (error "Macher-Agent Wire plugin (`macher-agent-wire') is not loaded"))
                   (let ((target-buf (or (when (macher-agent-valid-context-p context)
                                           (let ((ob (macher-agent-context-owner-buffer context)))
                                             (when (and (bufferp ob) (buffer-live-p ob)) ob)))
                                         (current-buffer))))
                     (funcall (symbol-function 'macher-agent-wire-inspect-context) target-buf)))))
