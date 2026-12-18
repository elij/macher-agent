;;; swarm_watch.el --- Async swarm runtime health watcher -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)
(require 'gptel)
(require 'macher-agent-core)

(setq macher-agent-swarm-watch-tool
      (gptel-make-tool
       :name "swarm_watch"
       :description "Watch live swarm member buffers for up to wait_seconds (polling every 1s). Returns early on incoming monitor messages, all members finished, silent stall (IDLE_NOT_SUBMITTED), or deadlock (all non-finished members WAITING_FOR_MSG with empty queues)."
       :category "perception"
       :include nil
       :args '((:name "members"
                :type "array"
                :items (:type "string")
                :description "Array of non-monitor swarm member buffer names to observe, for example [\"*worker-1*\" \"*worker-2*\" \"*verifier*\"].")
               (:name "wait_seconds"
                :type "number"
                :optional t
                :description "Maximum seconds to watch before returning a heartbeat snapshot (default 8, max 30).")
               (:name "stall_seconds"
                :type "number"
                :optional t
                :description "Seconds of unchanged wire activity on an ACTIVE member before flagging potential stall (default 25)."))
       :async t
       :function (lambda (callback members &optional wait-seconds stall-seconds)
                   (let ((thunk (funcall (get 'macher-agent-swarm-watch-tool 'ptc-function)
                                         members wait-seconds stall-seconds)))
                     (funcall thunk callback)))))

(put 'macher-agent-swarm-watch-tool 'ptc-function
     (lambda (members &optional wait-seconds stall-seconds context _root)
       (let* ((ctx-in-wait (and (null context) (macher-agent-valid-context-p wait-seconds)))
              (ctx-in-stall (and (null context) (not ctx-in-wait)
                                 (macher-agent-valid-context-p stall-seconds)))
              (raw-wait (if ctx-in-wait nil wait-seconds))
              (raw-stall (if (or ctx-in-wait ctx-in-stall) nil stall-seconds))
              (ctx (or (cond (ctx-in-wait wait-seconds)
                             (ctx-in-stall stall-seconds)
                             (t context))
                       (macher-agent-resolve-context (current-buffer))))
              (monitor-buf (or (when (macher-agent-valid-context-p ctx)
                                 (let ((ob (macher-agent-context-owner-buffer ctx)))
                                   (when (and (bufferp ob) (buffer-live-p ob)) ob)))
                               (current-buffer)))
              (member-list (cond
                            ((vectorp members) (append members nil))
                            ((listp members) members)
                            ((stringp members) (list members))
                            (t nil)))
              (max-wait (max 1 (min 30 (if (numberp raw-wait) (round raw-wait) 8))))
              (stall-thresh (max 10 (if (numberp raw-stall) (round raw-stall) 25))))
         (lambda (resolve)
           (if (null member-list)
               (funcall resolve "ERROR: `members' must be a non-empty array of buffer name strings.")
             (let* ((start-time (float-time))
                    (idle-streaks (make-hash-table :test 'equal))
                    (deadlock-streak 0)
                    (last-sizes (make-hash-table :test 'equal))
                    (last-change (make-hash-table :test 'equal))
                    (timer nil)
                    (done nil)
                    (scope (when (bound-and-true-p macher-agent-active-cancel-scope)
                             macher-agent-active-cancel-scope))
                    (cancel-cleanup nil))
               (cl-labels
                   ((buf-fsm-live-p (buf)
                      (or (cl-some
                           (lambda (entry)
                             (and (not (and (consp (car entry))
                                            (eq (caar entry) 'macher-agent-cancel-scope)))
                                  (let* ((f (cadr entry))
                                         (info (ignore-errors (gptel-fsm-info f))))
                                    (and (listp info)
                                         (eq (plist-get info :buffer) buf)))))
                           (bound-and-true-p gptel--request-alist))
                          (with-current-buffer buf
                            (or (and (fboundp 'gptel--fsm-live-p)
                                     (ignore-errors (gptel--fsm-live-p)))
                                (let ((af (bound-and-true-p macher-agent-active-fsm)))
                                  (and af (not (memq (ignore-errors (gptel-fsm-state af))
                                                     '(DONE ERRS ABRT nil)))))))))
                    (inspect-member (name &optional seed-only)
                      (let* ((resolved (or (ignore-errors (macher-agent-resolve-buffer-name name)) name))
                             (buf (or (get-buffer name) (get-buffer resolved)))
                             (now (float-time)))
                        (if (not (and buf (buffer-live-p buf)))
                            (list :name name :state "SUBMITTED" :idle 0 :idle-streak 0 :queued 0 :excerpt "buffer closed")
                          (let* ((bname (buffer-name buf))
                                 (task-id (with-current-buffer buf
                                            (bound-and-true-p macher-agent-current-task-id)))
                                 (u-state (macher-agent-unit-state-of buf))
                                 (finished (with-current-buffer buf
                                             (or (memq u-state '(idle disposed))
                                                 (bound-and-true-p macher-agent-turn-submission-delivered)
                                                 (null task-id))))
                                 (has-wake (not (null (macher-agent-get-wake-callback bname))))
                                 (has-fsm (or (eq u-state 'parked) (buf-fsm-live-p buf)))
                                 (queued (with-current-buffer buf
                                           (length (bound-and-true-p macher-agent-message-queue))))
                                 (wire-buf (or (when (fboundp 'macher-agent-wire-buffer-for)
                                                 (ignore-errors (macher-agent-wire-buffer-for buf)))
                                               buf))
                                 (wsize (if (and wire-buf (buffer-live-p wire-buf))
                                            (with-current-buffer wire-buf (buffer-size))
                                          0))
                                 (prev-size (gethash bname last-sizes))
                                 (_track (progn
                                           (when (or (null prev-size) (/= prev-size wsize))
                                             (puthash bname wsize last-sizes)
                                             (puthash bname now last-change))))
                                 (unchanged (round (- now (or (gethash bname last-change) now))))
                                 (excerpt
                                  (if (and wire-buf (buffer-live-p wire-buf))
                                      (with-current-buffer wire-buf
                                        (let* ((end (point-max))
                                               (beg (max (point-min) (- end 180)))
                                               (raw (buffer-substring-no-properties beg end)))
                                          (string-trim
                                           (replace-regexp-in-string "[ \t\n\r]+" " " raw))))
                                    ""))
                                 (state (cond
                                         (finished "SUBMITTED")
                                         (has-wake "WAITING_FOR_MSG")
                                         (has-fsm "ACTIVE")
                                         (t "IDLE_NOT_SUBMITTED"))))
                            (unless seed-only
                              (if (and (string= state "IDLE_NOT_SUBMITTED") (= queued 0))
                                  (puthash bname (1+ (or (gethash bname idle-streaks) 0)) idle-streaks)
                                (puthash bname 0 idle-streaks)))
                            (list :name bname
                                  :state state
                                  :idle unchanged
                                  :idle-streak (or (gethash bname idle-streaks) 0)
                                  :queued queued
                                  :excerpt excerpt)))))
                    (pop-monitor-messages ()
                      (when (and monitor-buf (buffer-live-p monitor-buf))
                        (with-current-buffer monitor-buf
                          (let ((q (bound-and-true-p macher-agent-message-queue)))
                            (when q
                              (setq-local macher-agent-message-queue nil)
                              (when (and (bound-and-true-p macher-agent-persistent-context)
                                         (macher-agent-context-p macher-agent-persistent-context))
                                (setf (macher-agent-session-message-queue
                                       (macher-agent-context-session macher-agent-persistent-context))
                                      nil))
                              q)))))
                    (format-snapshot (event snapshots incoming)
                      (concat
                       (format "EVENT: %s (elapsed=%ds)\n" event (round (- (float-time) start-time)))
                       (if incoming
                           (concat "INCOMING_MESSAGES:\n"
                                   (mapconcat (lambda (m) (format "- %s" m)) incoming "\n")
                                   "\n")
                         "")
                       "MEMBERS:\n"
                       (mapconcat
                        (lambda (s)
                          (format "- %s | state=%s | unchanged=%ds | queued=%d | last=%s"
                                  (plist-get s :name)
                                  (plist-get s :state)
                                  (plist-get s :idle)
                                  (plist-get s :queued)
                                  (plist-get s :excerpt)))
                        snapshots "\n")))
                    (finish (event snapshots incoming)
                      (unless done
                        (setq done t)
                        (when (and scope cancel-cleanup
                                   (fboundp 'macher-agent-cancel-scope-unregister))
                          (macher-agent-cancel-scope-unregister scope cancel-cleanup))
                        (when (timerp timer) (cancel-timer timer))
                        (funcall resolve (format-snapshot event snapshots incoming))))
                    (tick ()
                      (cond
                       (done nil)
                       ((not (and monitor-buf (buffer-live-p monitor-buf)))
                        (setq done t)
                        (when (timerp timer) (cancel-timer timer)))
                       (t
                        (let* ((incoming (pop-monitor-messages))
                               (snaps (mapcar #'inspect-member member-list))
                               (all-done (cl-every (lambda (s) (string= (plist-get s :state) "SUBMITTED")) snaps))
                               (active-cnt (cl-count-if (lambda (s) (string= (plist-get s :state) "ACTIVE")) snaps))
                               (idle-cnt (cl-count-if (lambda (s) (string= (plist-get s :state) "IDLE_NOT_SUBMITTED")) snaps))
                               (waiting-empty-cnt (cl-count-if
                                                   (lambda (s)
                                                     (and (string= (plist-get s :state) "WAITING_FOR_MSG")
                                                          (= (plist-get s :queued) 0)))
                                                   snaps))
                               (silent-stall (cl-some (lambda (s)
                                                        (and (string= (plist-get s :state) "IDLE_NOT_SUBMITTED")
                                                             (>= (plist-get s :idle-streak) 5)))
                                                      snaps))
                               (active-stuck (cl-some (lambda (s)
                                                        (and (string= (plist-get s :state) "ACTIVE")
                                                             (>= (plist-get s :idle) stall-thresh)))
                                                      snaps))
                               (elapsed (- (float-time) start-time)))
                          (if (and (= active-cnt 0) (= idle-cnt 0) (> waiting-empty-cnt 0))
                              (setq deadlock-streak (1+ deadlock-streak))
                            (setq deadlock-streak 0))
                          (cond
                           (incoming (finish "INCOMING_MESSAGE" snaps incoming))
                           (all-done (finish "ALL_MEMBERS_FINISHED" snaps nil))
                           (silent-stall (finish "SILENT_STALL" snaps nil))
                           ((>= deadlock-streak 3) (finish "DEADLOCK" snaps nil))
                           (active-stuck (finish "ACTIVE_STALL" snaps nil))
                           ((>= elapsed max-wait) (finish "HEARTBEAT" snaps nil))))))))
                 (mapc (lambda (m) (inspect-member m t)) member-list)
                 (let ((imm-in (pop-monitor-messages))
                       (imm-snaps (mapcar #'inspect-member member-list)))
                   (cond
                    (imm-in (finish "INCOMING_MESSAGE" imm-snaps imm-in))
                    ((cl-every (lambda (s) (string= (plist-get s :state) "SUBMITTED")) imm-snaps)
                     (finish "ALL_MEMBERS_FINISHED" imm-snaps nil))
                    (t
                     (when (and scope (fboundp 'macher-agent-cancel-scope-register))
                       (setq cancel-cleanup
                             (lambda ()
                               (setq done t)
                               (when (timerp timer) (cancel-timer timer))))
                       (macher-agent-cancel-scope-register scope cancel-cleanup))
                     (setq timer (run-at-time 1.0 1.0 #'tick))))))))))))
