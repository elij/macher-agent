;;; schedule_oneshot_trigger.el --- One-shot wire-push trigger tool -*- lexical-binding: t; -*-

(setq macher-agent-schedule-oneshot-trigger-tool
      (gptel-make-tool
       :name "schedule_oneshot_trigger"
       :description "Schedule a one-shot follow-up reminder for this buffer at a future delay or clock time. Delivered automatically as a wire-only push turn without modifying the user-facing chat buffer."
       :category "event"
       :include nil
       :args '((:name "time" :type "string"
                      :description "Relative duration (e.g. \"30 sec\", \"5 min\", \"2 hours\") or 24h clock time (e.g. \"14:30\", rolled to tomorrow if already past today).")
               (:name "comment" :type "string"
                      :description "Reminder or instruction text delivered back to this buffer when the trigger fires.")
               (:name "id" :type "string"
                      :description "Optional trigger identifier scoped to this buffer. Reusing an existing ID replaces the earlier pending trigger."
                      :optional t))
       :async t
       :function (macher-agent-with-presentation-context (time comment &optional id)
                   (macher-agent-schedule-oneshot-trigger time comment id context))))
