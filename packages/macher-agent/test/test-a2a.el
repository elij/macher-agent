;;; test-a2a.el --- Agent-to-agent orchestration, focus semantics, and reaping -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Specification 6: Agent-to-agent (A2A) orchestration, focus semantics, and reaping
;; A2A-01, A2A-02, A2A-03, A2A-04, A2A-05, A2A-06, A2A-07, A2A-08, A2A-09, A2A-10, A2A-11, A2A-12, A2A-13, A2A-14, A2A-15, A2A-16, A2A-17, A2A-18, A2A-19

;;; Code:

(require 'cl-lib)
(require 'buttercup)
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name default-directory)))
(require 'macher-agent-test-helpers)

(describe "6. Agent-to-agent (A2A) orchestration, focus semantics, and reaping"

          (before-each
           (macher-agent-test-reset-env))

          ;; --------------------------------------------------------------------------
          ;; A2A-01
          ;; --------------------------------------------------------------------------
          (it "A2A-01: delegates tasks via delegate_tasks_to_subagents with routing stack and ordered results"
              (macher-agent-test-with-git-workspace (root parent-ctx parent-buf)
                                                    (let* ((tasks (vector (list :buffer_name "*a2a-01-worker-1*" :presets ["default"] :instructions "Compute 2+2")
                                                                          (list :buffer_name "*a2a-01-worker-2*" :presets ["default"] :instructions "Compute 3*3")))
                                                           (aggregated-result nil))
                                                      (with-current-buffer parent-buf
                                                        (cl-letf (((symbol-function 'gptel-send)
                                                                   (lambda ()
                                                                     (let* ((cur-buf (current-buffer))
                                                                            (tid macher-agent-current-task-id)
                                                                            (ans (if (string-match-p "worker-1" (buffer-name cur-buf)) "Answer: 4" "Answer: 9")))
                                                                       ;; Verify sub-agent has routing frame pushed and receives submit_task_result and directive
                                                                       (expect (length macher-agent-routing-stack) :to-equal 1)
                                                                       (expect (plist-get (car macher-agent-routing-stack) :originator-name)
                                                                               :to-equal (buffer-name parent-buf))
                                                                       (let ((tx-state (macher-agent-run-pipeline
                                                                                        'transmission
                                                                                        (make-macher-agent-transmission-state
                                                                                         :target-buffer cur-buf
                                                                                         :tools (when (boundp 'gptel-tools) gptel-tools)))))
                                                                         (expect (cl-some (lambda (tl) (equal (macher-agent-canonical-tool-name tl) "submit_task_result"))
                                                                                          (macher-agent-transmission-state-tools tx-state))
                                                                                 :to-be-truthy)
                                                                         (expect (macher-agent-transmission-state-compiled-prompt tx-state)
                                                                                 :to-match "`submit_task_result`"))
                                                                       ;; Call submit_task_result
                                                                       (macher-agent-submit-task-result ans tid macher-agent-persistent-context)))))
                                                          ;; Execute delegation
                                                          (macher-agent-delegate-tasks
                                                           tasks
                                                           (lambda (res) (setq aggregated-result res))
                                                           parent-ctx)))

                                                      ;; Await aggregated results in exact order of input vector
                                                      (macher-agent-test-wait-until (lambda () aggregated-result) 5.0)
                                                      (expect (stringp aggregated-result) :to-be t)
                                                      (expect aggregated-result :to-match "Answer: 4")
                                                      (expect aggregated-result :to-match "Answer: 9")
                                                      (expect (string-match-p "Answer: 4" aggregated-result)
                                                              :to-be-less-than
                                                              (string-match-p "Answer: 9" aggregated-result)))))

          ;; --------------------------------------------------------------------------
          ;; A2A-02
          ;; --------------------------------------------------------------------------
          (it "A2A-02: enforces single active batch, hands off slow batch past threshold, parks on DONE, and wakes via push"
              (macher-agent-test-with-git-workspace (_root parent-ctx parent-buf)
                (let* ((macher-agent-async-handoff-timeout 0.05)
                       (handoff-res nil)
                       (second-batch-res nil)
                       (push-received nil)
                       (macher-agent-send-push-turn-function
                        (lambda (buf prompt)
                          (setq push-received (list :buf buf :prompt prompt))))
                       (pending-submit nil))
                  (with-current-buffer parent-buf
                    (let ((fake-fsm (gptel-make-fsm :state 'TOOL :info (list :buffer parent-buf))))
                      (setq-local macher-agent-active-fsm fake-fsm)
                      (macher-agent-unit-set-state parent-buf 'running)
                      (cl-letf (((symbol-function 'gptel-send)
                                 (lambda ()
                                   (let ((cur (current-buffer))
                                         (tid macher-agent-current-task-id)
                                         (ctx macher-agent-persistent-context))
                                     (setq pending-submit
                                           (lambda ()
                                             (with-current-buffer cur
                                               (macher-agent-submit-task-result "Delayed-Worker-Result" tid ctx))))))))
                        (macher-agent-delegate-tasks
                         (vector (list :buffer_name "*a2a-02-slow*" :instructions "Take a while"))
                         (lambda (res) (setq handoff-res res))
                         parent-ctx)
                        ;; Second concurrent batch must be rejected (NoSpawnWhileExecuting)
                        (macher-agent-delegate-tasks
                         (vector (list :buffer_name "*a2a-02-second*" :instructions "Should fail"))
                         (lambda (res) (setq second-batch-res res))
                         parent-ctx))
                      (expect second-batch-res :to-match "already executing")
                      ;; Wait for sync handoff threshold
                      (macher-agent-test-wait-until (lambda () handoff-res) 2.0)
                      (expect handoff-res :to-match "\\[ASYNC HANDOFF\\]")
                      (expect (macher-agent-unit-active-batch (macher-agent-unit-ensure parent-buf)) :not :to-be nil)
                      ;; Parent finishes current turn -> transitions to parked!
                      (setq-local macher-agent-active-fsm nil)
                      (macher-agent-unit-on-turn-end parent-buf 'DONE)
                      (expect (macher-agent-unit-state-of parent-buf) :to-equal 'parked)
                      ;; Now delayed sub-agent submits -> clears active-batch and fires wire-only push wake!
                      (funcall pending-submit)
                      (macher-agent-test-wait-until (lambda () push-received) 2.0)
                      (expect (plist-get push-received :buf) :to-equal parent-buf)
                      (expect (plist-get push-received :prompt) :to-match "Delayed-Worker-Result")
                      (expect (macher-agent-unit-active-batch (macher-agent-unit-ensure parent-buf)) :to-be nil))))))

          ;; --------------------------------------------------------------------------
          ;; A2A-03
          ;; --------------------------------------------------------------------------
          (it "A2A-03: invokes macher-agent-display-subagent-fn only for foreground subagents"
              (macher-agent-test-with-git-workspace (root parent-ctx parent-buf)
                                                    (let* ((displayed-buffers nil)
                                                           (recorder (lambda (b) (push (buffer-name b) displayed-buffers)))
                                                           (macher-agent-display-subagent-fn recorder)
                                                           (fg-buf (get-buffer-create "*a2a-03-fg*"))
                                                           (bg-buf (get-buffer-create "*a2a-03-bg*")))
                                                      (unwind-protect
                                                          (progn
                                                            ;; Dispatch foreground sub-agent (:background nil)
                                                            (macher-agent-a2a-pipe--acquire-target
                                                             (list :a2a-msg (make-macher-agent-transit-payload :metadata '(:background nil))
                                                                   :target (buffer-name fg-buf)
                                                                   :target-name (buffer-name fg-buf)
                                                                   :shared-state (list :parent-buffer parent-buf)))
                                                            ;; Dispatch background sub-agent (:background t)
                                                            (macher-agent-a2a-pipe--acquire-target
                                                             (list :a2a-msg (make-macher-agent-transit-payload :metadata '(:background t))
                                                                   :target (buffer-name bg-buf)
                                                                   :target-name (buffer-name bg-buf)
                                                                   :shared-state (list :parent-buffer parent-buf)))
                                                            ;; Display function called for foreground, but not for background
                                                            (expect (member "*a2a-03-fg*" displayed-buffers) :to-be-truthy)
                                                            (expect (member "*a2a-03-bg*" displayed-buffers) :to-be nil))
                                                        (when (buffer-live-p fg-buf) (kill-buffer fg-buf))
                                                        (when (buffer-live-p bg-buf) (kill-buffer bg-buf))))))

          ;; --------------------------------------------------------------------------
          ;; A2A-04
          ;; --------------------------------------------------------------------------
          (it "A2A-04: signals contract violation error when submit_task_result is invoked without task-id or routing stack"
              (macher-agent-test-with-git-workspace (root ctx owner-buf)
                                                    (progn
                                                      ;; In root orchestrator buffer: routing-stack and current-task-id are empty
                                                      (with-current-buffer owner-buf
                                                        (setq-local macher-agent-routing-stack nil)
                                                        (setq-local macher-agent-current-task-id nil)
                                                        (expect (macher-agent-submit-task-result "Premature answer" nil ctx)
                                                                :to-throw 'error)
                                                        (expect (macher-agent-test-invoke-tool
                                                                 macher-agent-submit-task-result-tool
                                                                 "Premature answer")
                                                                :to-match "^ERROR:"))

                                                      ;; Inside a sub-agent launched with :background t
                                                      (let ((bg-buf (generate-new-buffer "*a2a-04-bg-orphan*")))
                                                        (unwind-protect
                                                            (with-current-buffer bg-buf
                                                              (setq-local macher-agent-routing-stack nil)
                                                              (setq-local macher-agent-current-task-id nil)
                                                              (expect (macher-agent-submit-task-result "Orphan answer" nil nil)
                                                                      :to-throw 'error))
                                                          (when (buffer-live-p bg-buf) (kill-buffer bg-buf)))))))

          ;; --------------------------------------------------------------------------
          ;; A2A-05
          ;; --------------------------------------------------------------------------
          (it "A2A-05: detects circular routing and halts transmission with error payload"
              (let* ((parent-name "*a2a-05-circular-parent*")
                     (parent-buf (get-buffer-create parent-name))
                     (msg (make-macher-agent-transit-payload
                           :target-buffer parent-name
                           :metadata (list :buffer_name parent-name)))
                     (state (list :a2a-msg msg
                                  :shared-state (list :parent-buffer parent-buf))))
                (unwind-protect
                    (let* ((res (macher-agent-a2a-pipe--validate-routing state))
                           (err-payload (plist-get res :error-payload)))
                      (expect err-payload :not :to-be nil)
                      (expect (plist-get err-payload :status) :to-equal 'error)
                      (expect (plist-get err-payload :error) :to-match "Circular routing detected"))
                  (when (buffer-live-p parent-buf) (kill-buffer parent-buf)))))

          ;; --------------------------------------------------------------------------
          ;; A2A-06
          ;; --------------------------------------------------------------------------
          (it "A2A-06: assigns fresh unique UUID when task-id collides with existing registered callback"
              (let* ((existing-id "task-collision-id-100")
                     (child-buf (get-buffer-create "*a2a-06-child*"))
                     (state (list :a2a-msg (make-macher-agent-transit-payload :task-id existing-id)
                                  :child-buf child-buf
                                  :shared-state (list :results (make-hash-table :test 'equal)
                                                      :total 1
                                                      :final-callback nil
                                                      :parent-buffer (current-buffer)
                                                      :original-payloads nil))))
                (unwind-protect
                    (progn
                      ;; Pre-register the existing ID
                      (puthash existing-id #'ignore macher-agent-task-callbacks)
                      (let* ((bound-state (macher-agent-a2a-pipe--bind-closure state))
                             (msg (plist-get bound-state :a2a-msg))
                             (assigned-id (macher-agent-transit-payload-task-id msg)))
                        ;; Pipeline assigns a fresh unique UUID
                        (expect assigned-id :not :to-equal existing-id)
                        (expect (string-prefix-p "task-" assigned-id) :to-be t)
                        ;; Existing callback is preserved
                        (expect (gethash existing-id macher-agent-task-callbacks) :to-equal #'ignore)))
                  (remhash existing-id macher-agent-task-callbacks)
                  (when (buffer-live-p child-buf) (kill-buffer child-buf)))))

          ;; --------------------------------------------------------------------------
          ;; A2A-07
          ;; --------------------------------------------------------------------------
          (it "A2A-07: triggers parent error callback when awaited sub-agent halts without submitting result"
              (let* ((task-id "task-halt-07")
                     (child-buf (get-buffer-create "*a2a-07-child*"))
                     (error-received nil))
                (unwind-protect
                    (progn
                      (macher-agent-register-task-callback task-id (lambda (res) (setq error-received res)))
                      (with-current-buffer child-buf
                        (setq-local macher-agent-current-task-id task-id)
                        (macher-agent-unit-set-lifecycle child-buf 'task)
                        (macher-agent-unit-set-state child-buf 'running)
                        ;; Simulate LLM turn response completing without invoking submit_task_result
                        (macher-agent-unit-post-response (point-min) (point-max)))

                      ;; Parent error callback is invoked with failure notification
                      (expect error-received :not :to-be nil)
                      (expect (plist-get error-received :status) :to-equal 'error)
                      (expect (plist-get error-received :error) :to-match "Agent halted without invoking submit_task_result\\|Sub-agent halted before submitting task result")
                      ;; Task callback is cleaned up
                      (expect (macher-agent-get-task-callback task-id) :to-be nil))
                  (when (buffer-live-p child-buf) (kill-buffer child-buf)))))

          ;; --------------------------------------------------------------------------
          ;; A2A-08
          ;; --------------------------------------------------------------------------
          (it "A2A-08: disposes and kills ephemeral task sub-agent upon completion while persistent session sub-agent survives"
              (macher-agent-test-with-git-workspace (root parent-ctx parent-buf)
                                                    (let* ((eph-buf (macher-agent-add-subagent "*a2a-08-ephemeral*" nil parent-buf nil parent-ctx))
                                                           (pers-buf (macher-agent-add-subagent "*a2a-08-persistent*" nil parent-buf nil parent-ctx)))
                                                      ;; Configure ephemeral task sub-agent vs persistent session sub-agent
                                                      (macher-agent-unit-set-lifecycle eph-buf 'task parent-buf)
                                                      (macher-agent-unit-set-lifecycle pers-buf 'session)

                                                      ;; Register in active subagents and ownership
                                                      (setq macher-agent-active-subagents
                                                            (list (cons (buffer-name eph-buf) root)
                                                                  (cons (buffer-name pers-buf) root)))
                                                      (puthash (buffer-name parent-buf)
                                                               (list (buffer-name eph-buf) (buffer-name pers-buf))
                                                               macher-agent-a2a-ownership)

                                                      ;; Settle both on normal completion and reap
                                                      (macher-agent-unit-settle-done eph-buf)
                                                      (macher-agent-unit-settle-done pers-buf)
                                                      (expect (macher-agent-unit-disposed-p eph-buf) :to-be t)
                                                      (expect (macher-agent-unit-state-of pers-buf) :to-equal 'idle)
                                                      (macher-agent-reap-buffer eph-buf)
                                                      (macher-agent-reap-buffer pers-buf)

                                                      ;; Ephemeral sub-agent is killed and cleaned from ownership
                                                      (expect (buffer-live-p eph-buf) :to-be nil)
                                                      (expect (assoc "*a2a-08-ephemeral*" macher-agent-active-subagents) :to-be nil)
                                                      (expect (member "*a2a-08-ephemeral*"
                                                                      (gethash (buffer-name parent-buf) macher-agent-a2a-ownership))
                                                              :to-be nil)

                                                      ;; Persistent session sub-agent buffer remains live and registered
                                                      (expect (buffer-live-p pers-buf) :to-be t)
                                                      (expect (assoc "*a2a-08-persistent*" macher-agent-active-subagents) :not :to-be nil)
                                                      (kill-buffer pers-buf))))

          ;; --------------------------------------------------------------------------
          ;; A2A-09
          ;; --------------------------------------------------------------------------
          (it "A2A-09: explicitly reaps persistent sub-agent when synchronously marked disposed"
              (let ((pers-buf (get-buffer-create "*a2a-09-pers*"))
                    (parent-name "*a2a-09-parent*"))
                (unwind-protect
                    (progn
                      (macher-agent-unit-set-lifecycle pers-buf 'session)
                      (macher-agent-unit-set-state pers-buf 'disposed)
                      (setq macher-agent-active-subagents (list (cons "*a2a-09-pers*" "/tmp")))
                      (puthash parent-name (list "*a2a-09-pers*") macher-agent-a2a-ownership)

                      ;; Call reaper
                      (macher-agent-reap-buffer pers-buf)

                      ;; Buffer is killed and cleaned from all registries
                      (expect (buffer-live-p pers-buf) :to-be nil)
                      (expect (assoc "*a2a-09-pers*" macher-agent-active-subagents) :to-be nil)
                      (expect (gethash parent-name macher-agent-a2a-ownership) :to-equal nil))
                  (when (buffer-live-p pers-buf) (kill-buffer pers-buf)))))

          ;; --------------------------------------------------------------------------
          ;; A2A-10
          ;; --------------------------------------------------------------------------
          (it "A2A-10: rejects sub-agent task batch containing duplicate target buffer names"
              (let* ((payload-1 (make-macher-agent-transit-payload
                                 :transit-type :task-delegation
                                 :type 'TASK_DELEGATION
                                 :task-id "task-dup-1"
                                 :metadata (list :buffer_name "*a2a-worker-dup*")))
                     (payload-2 (make-macher-agent-transit-payload
                                 :transit-type :task-delegation
                                 :type 'TASK_DELEGATION
                                 :task-id "task-dup-2"
                                 :metadata (list :buffer_name "*a2a-worker-dup*")))
                     (batch (vector payload-1 payload-2))
                     (dispatch-result nil))
                (macher-agent-a2a-dispatch
                 batch
                 (lambda (res)
                   (setq dispatch-result res)))
                (expect dispatch-result :to-match "ERROR: Duplicate target buffer in sub-agent batch.")))

          ;; --------------------------------------------------------------------------
          ;; A2A-11
          ;; --------------------------------------------------------------------------
          (it "A2A-11: rejects delegation to target sub-agent buffer already running a task"
              (let* ((busy-buf (get-buffer-create "*a2a-busy-worker*"))
                     (task-id "task-busy-01")
                     (ctx (macher-agent-make-context :id "busy-ctx"))
                     (session (macher-agent-context-session ctx)))
                (unwind-protect
                    (progn
                      (setf (macher-agent-session-state session) :running)
                      (with-current-buffer busy-buf
                        (setq-local macher-agent-persistent-context ctx))
                      (let* ((msg (make-macher-agent-transit-payload
                                   :transit-type :task-delegation
                                   :type 'TASK_DELEGATION
                                   :task-id task-id
                                   :metadata (list :buffer_name (buffer-name busy-buf))))
                             (state (list :a2a-msg msg
                                          :shared-state (list :parent-buffer (current-buffer))))
                             (res (macher-agent-a2a-pipe--validate-routing state))
                             (err-payload (plist-get res :error-payload)))
                        (expect err-payload :not :to-be nil)
                        (expect (plist-get err-payload :status) :to-equal 'error)
                        (expect (plist-get err-payload :error) :to-match "already busy running a task")))
                  (when (buffer-live-p busy-buf) (kill-buffer busy-buf)))))

          ;; --------------------------------------------------------------------------
          ;; A2A-12
          ;; --------------------------------------------------------------------------
          (it "A2A-12: unwinds all routing stack frames when sub-agent halts prematurely"
              (let* ((task-id-1 "nested-task-parent")
                     (task-id-2 "nested-task-child")
                     (subagent-buf (get-buffer-create "*a2a-nested-subagent*"))
                     (errors-received nil))
                (unwind-protect
                    (progn
                      ;; Register callbacks for both nested callers
                      (macher-agent-register-task-callback
                       task-id-1
                       (lambda (res) (push (cons task-id-1 res) errors-received)))
                      (macher-agent-register-task-callback
                       task-id-2
                       (lambda (res) (push (cons task-id-2 res) errors-received)))
                      (with-current-buffer subagent-buf
                        ;; Push two routing frames
                        (macher-agent-push-routing task-id-1 "*parent-caller-1*" t)
                        (macher-agent-push-routing task-id-2 "*parent-caller-2*" t)
                        (macher-agent-unit-set-lifecycle subagent-buf 'session)
                        (macher-agent-unit-set-state subagent-buf 'running)
                        ;; Trigger premature halt settlement
                        (macher-agent-unit-post-response (point-min) (point-max)))

                      ;; Both callbacks were invoked and routing stack is completely empty
                      (expect (length errors-received) :to-equal 2)
                      (expect (with-current-buffer subagent-buf macher-agent-routing-stack) :to-equal nil)
                      (expect (with-current-buffer subagent-buf macher-agent-current-task-id) :to-equal nil)
                      (let ((err1 (cdr (assoc task-id-1 errors-received)))
                            (err2 (cdr (assoc task-id-2 errors-received))))
                        (expect (plist-get err1 :status) :to-equal 'error)
                        (expect (plist-get err2 :status) :to-equal 'error)
                        (expect (plist-get err1 :error) :to-match "Sub-agent halted before submitting task result")
                        (expect (plist-get err2 :error) :to-match "Sub-agent halted before submitting task result")))
                  (when (buffer-live-p subagent-buf) (kill-buffer subagent-buf)))))

          ;; --------------------------------------------------------------------------
          ;; A2A-13
          ;; --------------------------------------------------------------------------
          (it "A2A-13: preserves sub-agent header directive, fires ui-show once, routes TRET->DONE with nil tracking-marker, returns PTC list, and reaps ephemeral worker"
              (macher-agent-test-with-git-workspace (root parent-ctx parent-buf)
                                                    (let* ((worker-sys "You are the dedicated worker preset.")
                                                           (ui-show-calls 0)
                                                           (wait-entries 0)
                                                           (done-entries 0)
                                                           (header-directive-matched nil)
                                                           (ptc-result nil)
                                                           (ptc-error nil))
                                                      (with-current-buffer parent-buf
                                                        (setq-local gptel--known-presets
                                                                    (cons (cons 'worker-preset (list :system worker-sys :description "Worker"))
                                                                          gptel--known-presets))
                                                        (setq-local gptel-directives
                                                                    (cons (cons 'worker-preset worker-sys)
                                                                          gptel-directives)))
                                                      (let ((macher-agent-display-subagent-fn
                                                             (lambda (_buf) (setq ui-show-calls (1+ ui-show-calls)))))
                                                        (cl-letf (((symbol-function 'gptel-send)
                                                                   (lambda ()
                                                                     (let* ((child-buf (current-buffer))
                                                                            (start-m (copy-marker (point-max)))
                                                                            (track-m (copy-marker (point-max) t))
                                                                            (info (list :buffer child-buf
                                                                                        :backend (or gptel-backend
                                                                                                     (bound-and-true-p gptel--openai)
                                                                                                     (gptel-make-openai "test-openai" :stream nil))
                                                                                        :data (list :messages (vector))
                                                                                        :position start-m
                                                                                        :tracking-marker track-m
                                                                                        :include-tool-results t
                                                                                        :callback #'ignore
                                                                                        :tool-result (list (list nil nil "SUCCESS: Result submitted."))
                                                                                        :tool-use (list (list :id "call_1" :name "submit_task_result" :result "SUCCESS: Result submitted."))))
                                                                            (fsm (gptel-make-fsm
                                                                                  :state 'TOOL
                                                                                  :table (copy-alist gptel-send--transitions)
                                                                                  :handlers (list (cons 'WAIT (list (lambda (_f) (setq wait-entries (1+ wait-entries)))))
                                                                                                  (cons 'TRET (list #'gptel--handle-tool-result))
                                                                                                  (cons 'DONE (list #'gptel--handle-post-insert
                                                                                                                    #'gptel--fsm-last
                                                                                                                    (lambda (_f) (setq done-entries (1+ done-entries))))))
                                                                                  :info info)))
                                                                       ;; Verify sub-agent buffer's gptel-system-prompt matches gptel-directives for header line
                                                                       (setq header-directive-matched
                                                                             (car-safe (rassoc gptel-system-prompt gptel-directives)))
                                                                       (macher-agent-fsm-hijack-transform fsm)
                                                                       ;; Run submit_task_result while child FSM is in TOOL state (as inside PTC/tool execution)
                                                                       (run-at-time
                                                                        0.01 nil
                                                                        (lambda ()
                                                                          (when (buffer-live-p child-buf)
                                                                            (with-current-buffer child-buf
                                                                              (macher-agent-submit-task-result
                                                                               "Worker-Report-42" nil macher-agent-persistent-context)
                                                                              ;; Complete TOOL -> TRET (sets :tracking-marker nil) -> DONE transition
                                                                              (gptel--fsm-transition fsm)))))))))
                                                          (with-current-buffer parent-buf
                                                            (macher-agent-delegate-tasks
                                                             (vector (list :buffer_name "*a2a-13-worker*"
                                                                           :presets ["worker-preset"]
                                                                           :instructions "Run check"))
                                                             (lambda (answers)
                                                               (setq ptc-result (format "ORCH:%s" (car answers))))
                                                             parent-ctx
                                                             t)))
                                                        (macher-agent-test-wait-until (lambda () (or ptc-result ptc-error)) 5.0)
                                                        (expect ptc-error :to-be nil)
                                                        (expect ptc-result :to-equal "ORCH:Worker-Report-42")
                                                        (expect header-directive-matched :to-equal 'worker-preset)
                                                        (expect ui-show-calls :to-equal 1)
                                                        (expect wait-entries :to-equal 0)
                                                        (expect done-entries :to-equal 1)
                                                        ;; Ephemeral sub-agent buffer is reaped on timer after DONE even though TRET cleared :tracking-marker
                                                        (macher-agent-test-wait-until (lambda () (null (get-buffer "*a2a-13-worker*"))) 5.0)
                                                        (expect (get-buffer "*a2a-13-worker*") :to-be nil)))))

          ;; --------------------------------------------------------------------------
          ;; A2A-14
          ;; --------------------------------------------------------------------------
          (it "A2A-14: reaps task-lifecycle workers on completion or halt while keeping session workers open on failure"
              (macher-agent-test-with-git-workspace (_root parent-ctx parent-buf)
                                                    (unwind-protect
                                                        (with-current-buffer parent-buf
                                                          (let* ((spawned-buf (macher-agent-add-subagent "*a2a-14-spawned*" nil parent-buf (macher-agent-context-project-root parent-ctx) parent-ctx))
                                                                 (spawned-name (buffer-name spawned-buf))
                                                                 (session-buf (macher-agent-add-subagent "*a2a-14-session-halted*" nil parent-buf (macher-agent-context-project-root parent-ctx) parent-ctx))
                                                                 (deleg-res nil)
                                                                 (halt-res nil)
                                                                 (session-halt-res nil))
                                                            (macher-agent-unit-set-lifecycle session-buf 'session)
                                                            (expect (buffer-live-p (get-buffer spawned-name)) :to-be t)
                                                            ;; 1. Delegating to both a spawned buffer and a fresh nil-preset buffer reaps both upon completion
                                                            (cl-letf (((symbol-function 'gptel-send)
                                                                       (lambda ()
                                                                         (macher-agent-submit-task-result "Done-OK" nil macher-agent-persistent-context)
                                                                         (macher-agent-unit-on-turn-end (current-buffer) 'DONE))))
                                                              (macher-agent-delegate-tasks
                                                               (vector (list :buffer_name spawned-name :instructions "Task A")
                                                                       (list :buffer_name "*a2a-14-nil-preset*" :instructions "Task B"))
                                                               (lambda (r) (setq deleg-res r))
                                                               parent-ctx))
                                                            (macher-agent-test-wait-until (lambda () deleg-res) 5.0)
                                                            (macher-agent-test-wait-until
                                                             (lambda () (and (null (get-buffer spawned-name))
                                                                             (null (get-buffer "*a2a-14-nil-preset*"))))
                                                             5.0)
                                                            (expect (get-buffer spawned-name) :to-be nil)
                                                            (expect (get-buffer "*a2a-14-nil-preset*") :to-be nil)

                                                            ;; 2. Halted ephemeral task worker notifies parent and disposes cleanly (zero leaked buffers)
                                                            (cl-letf (((symbol-function 'gptel-send)
                                                                       (lambda ()
                                                                         (macher-agent-unit-on-turn-end (current-buffer) 'DONE))))
                                                              (macher-agent-delegate-tasks
                                                               (vector (list :buffer_name "*a2a-14-halted*" :instructions "Task C"))
                                                               (lambda (r) (setq halt-res r))
                                                               parent-ctx))
                                                            (macher-agent-test-wait-until (lambda () halt-res) 5.0)
                                                            (macher-agent-test-wait-until (lambda () (null (get-buffer "*a2a-14-halted*"))) 2.0)
                                                            (expect halt-res :to-match "halted")
                                                            (expect (get-buffer "*a2a-14-halted*") :to-be nil)

                                                            ;; 3. Halted persistent session worker notifies parent, enters failed state, and stays open
                                                            (cl-letf (((symbol-function 'gptel-send)
                                                                       (lambda ()
                                                                         (macher-agent-unit-on-turn-end (current-buffer) 'DONE))))
                                                              (macher-agent-delegate-tasks
                                                               (vector (list :buffer_name (buffer-name session-buf) :instructions "Task D"))
                                                               (lambda (r) (setq session-halt-res r))
                                                               parent-ctx))
                                                            (macher-agent-test-wait-until (lambda () session-halt-res) 5.0)
                                                            (sleep-for 0.05)
                                                            (expect session-halt-res :to-match "halted")
                                                            (expect (buffer-live-p session-buf) :to-be t)
                                                            (expect (macher-agent-unit-state-of session-buf) :to-equal 'failed)))
                                                      (dolist (bn '("*a2a-14-spawned*" "*a2a-14-nil-preset*" "*a2a-14-halted*" "*a2a-14-session-halted*"))
                                                        (when-let* ((b (get-buffer bn)))
                                                          (kill-buffer b))))))

          ;; --------------------------------------------------------------------------
          ;; A2A-15
          ;; --------------------------------------------------------------------------
          (it "A2A-15: formats submit_task_result directive with backticks and compiles it at final footer position"
              (macher-agent-test-with-git-workspace (root parent-ctx parent-buf)
                                                    (let ((subagent-buf (get-buffer-create "*test-a2a-15*")))
                                                      (unwind-protect
                                                          (with-current-buffer subagent-buf
                                                            (setq-local gptel-system-prompt "Base system instructions.")
                                                            (setq-local macher-agent-boot-directive "Initial boot directive.")
                                                            (macher-agent-push-routing "task-a2a-15" (buffer-name parent-buf) t)
                                                            (setq-local gptel-tools (list macher-agent-submit-task-result-tool))
                                                            (let* ((tools (list macher-agent-submit-task-result-tool))
                                                                   (state (make-macher-agent-transmission-state
                                                                           :target-buffer subagent-buf
                                                                           :directives '("<available_skills>\nSome skills\n</available_skills>")
                                                                           :tools tools))
                                                                   (tx-state (macher-agent-run-pipeline 'transmission state))
                                                                   (compiled (macher-agent-transmission-state-compiled-prompt tx-state)))
                                                              ;; 1. Directive contains markdown backticks `submit_task_result`
                                                              (expect compiled :to-match "CRITICAL DIRECTIVE: You MUST use the `submit_task_result` tool")
                                                              ;; 2. Directive does not use old Lisp quote `submit_task_result'
                                                              (expect compiled :not :to-match "the `submit_task_result' tool")
                                                              ;; 3. submit_task_result directive appears at the end after <available_skills>
                                                              (let ((skills-pos (string-match "<available_skills>" compiled))
                                                                    (submit-pos (string-match "CRITICAL DIRECTIVE: You MUST use the `submit_task_result` tool" compiled)))
                                                                (expect skills-pos :not :to-be nil)
                                                                (expect submit-pos :not :to-be nil)
                                                                (expect submit-pos :to-be-greater-than skills-pos))))
                                                        (when (buffer-live-p subagent-buf) (kill-buffer subagent-buf))))))

          ;; --------------------------------------------------------------------------
          ;; A2A-16
          ;; --------------------------------------------------------------------------
          (it "A2A-16: triggers corrective recovery on first plain-text miss and succeeds when second turn submits result"
              (let ((send-count 0)
                    (deleg-res nil)
                    (recovery-buf-text nil)
                    (gptel-prompt-prefix-alist '((fundamental-mode . "### ")
                                                 (text-mode . "### ")
                                                 (markdown-mode . "### ")
                                                 (org-mode . "### "))))
                (macher-agent-test-with-git-workspace (root parent-ctx parent-buf)
                                                      (unwind-protect
                                                          (with-current-buffer parent-buf
                                                            (cl-letf (((symbol-function 'gptel-send)
                                                                       (lambda ()
                                                                         (setq send-count (1+ send-count))
                                                                         (let* ((cur (current-buffer))
                                                                                (beg (point-max)))
                                                                           (if (= send-count 1)
                                                                               ;; Turn 1: model returns plain text without calling submit_task_result
                                                                               (progn
                                                                                 (goto-char (point-max))
                                                                                 (insert "\nAssistant: Preliminary answer in plain text.\n")
                                                                                 (let ((end (point-max)))
                                                                                   (put-text-property beg end 'gptel 'response)
                                                                                   (run-hook-with-args 'gptel-post-response-functions beg end)))
                                                                             ;; Turn 2: model invokes submit_task_result
                                                                             (setq recovery-buf-text (with-current-buffer cur (buffer-string)))
                                                                             (let ((tid macher-agent-current-task-id)
                                                                                   (ctx macher-agent-persistent-context))
                                                                               (goto-char (point-max))
                                                                               (insert "\nAssistant: Submitting final result.\n")
                                                                               (let ((end (point-max)))
                                                                                 (put-text-property beg end 'gptel 'response)
                                                                                 (macher-agent-submit-task-result "Recovery Answer 42" tid ctx)
                                                                                 (run-hook-with-args 'gptel-post-response-functions beg end))))))))
                                                              (macher-agent-delegate-tasks
                                                               (vector (list :buffer_name "*a2a-16-worker*" :instructions "Compute 42"))
                                                               (lambda (r) (setq deleg-res r))
                                                               parent-ctx)
                                                              (macher-agent-test-wait-until (lambda () deleg-res) 5.0)
                                                              ;; 1. gptel-send was invoked twice (initial turn + recovery turn)
                                                              (expect send-count :to-equal 2)
                                                              ;; 2. Recovery prompt avoids double-space after trailing-space prefix ("### ")
                                                              (expect recovery-buf-text :to-match "^### CRITICAL:")
                                                              (expect recovery-buf-text :not :to-match "###  CRITICAL:")
                                                              ;; 3. Aggregated result received the recovery answer
                                                              (expect deleg-res :to-match "Recovery Answer 42")
                                                              ;; 4. Ephemeral worker was cleanly reaped upon completion
                                                              (macher-agent-test-wait-until (lambda () (null (get-buffer "*a2a-16-worker*"))) 5.0)
                                                              (expect (get-buffer "*a2a-16-worker*") :to-be nil)
                                                              ;; 5. Verify prefix spacing for trailing-space, non-trailing-space, and empty prefixes
                                                              (dolist (spec '(("### " . "^### CRITICAL:")
                                                                              (">"    . "^> CRITICAL:")
                                                                              (""     . "^CRITICAL:")))
                                                                (with-temp-buffer
                                                                  (insert "Preliminary plain text.\n")
                                                                  (setq-local macher-agent-current-task-id "task-a2a-16-prefix")
                                                                  (macher-agent-unit-set-state (current-buffer) 'running)
                                                                  (let* ((gptel-prompt-prefix-alist (list (cons major-mode (car spec))))
                                                                         (captured nil)
                                                                         (hook-fn (macher-agent-make-transmit-response-hook #'ignore)))
                                                                    (cl-letf (((symbol-function 'gptel-send)
                                                                               (lambda () (setq captured (buffer-string)))))
                                                                      (funcall hook-fn (point-min) (point-max)))
                                                                    (expect captured :to-match (cdr spec))
                                                                    (expect captured :not :to-match "###  CRITICAL:"))))))
                                                        (when-let* ((b (get-buffer "*a2a-16-worker*")))
                                                          (kill-buffer b))))))

          ;; --------------------------------------------------------------------------
          ;; A2A-17
          ;; --------------------------------------------------------------------------
          (it "A2A-17: aborts on second consecutive plain-text miss, clears recovery pending, and unwinds routing frames"
              (let ((send-count 0)
                    (deleg-res nil))
                (macher-agent-test-with-git-workspace (root parent-ctx parent-buf)
                                                      (unwind-protect
                                                          (with-current-buffer parent-buf
                                                            (cl-letf (((symbol-function 'gptel-send)
                                                                       (lambda ()
                                                                         (setq send-count (1+ send-count))
                                                                         (let* ((cur (current-buffer))
                                                                                (beg (point-max)))
                                                                           (goto-char (point-max))
                                                                           (insert (format "\nAssistant: Plain text miss %d\n" send-count))
                                                                           (let ((end (point-max)))
                                                                             (put-text-property beg end 'gptel 'response)
                                                                             (run-hook-with-args 'gptel-post-response-functions beg end))))))
                                                              (macher-agent-delegate-tasks
                                                               (vector (list :buffer_name "*a2a-17-worker*" :instructions "Fail to submit"))
                                                               (lambda (r) (setq deleg-res r))
                                                               parent-ctx)
                                                              (macher-agent-test-wait-until (lambda () deleg-res) 5.0)
                                                              ;; 1. Exactly two sends occurred; no third send triggered
                                                              (expect send-count :to-equal 2)
                                                              ;; 2. Parent callback receives error stating the agent halted without submit_task_result
                                                              (expect (stringp deleg-res) :to-be t)
                                                              (expect deleg-res :to-match "Agent halted without invoking submit_task_result")
                                                              ;; 3. Recovery pending is cleared on worker buffer
                                                              (when-let* ((wb (get-buffer "*a2a-17-worker*")))
                                                                (expect (buffer-local-value 'macher-agent-submit-recovery-pending wb) :to-be nil)
                                                                ;; 4. Routing stack is completely unwound
                                                                (expect (buffer-local-value 'macher-agent-routing-stack wb) :to-be nil))))
                                                        (when-let* ((wb (get-buffer "*a2a-17-worker*")))
                                                          (kill-buffer wb))))))

          ;; --------------------------------------------------------------------------
          ;; A2A-18
          ;; --------------------------------------------------------------------------
          (it "A2A-18: hydrates base state preserving caller tools, merging with buffer tools, and respecting explicit local suppression"
              (let* ((tool-caller (gptel-make-tool :name "caller_tool" :description "Caller tool"))
                     (tool-buf (gptel-make-tool :name "buffer_tool" :description "Buffer tool"))
                     (tool-dup (gptel-make-tool :name "caller_tool" :description "Duplicate caller tool")))
                ;; 1. Caller tools and buffer-local tools are merged without duplicates
                (with-temp-buffer
                  (setq-local gptel-tools (list tool-buf tool-dup))
                  (let* ((st (make-macher-agent-transmission-state
                              :target-buffer (current-buffer)
                              :tools (list tool-caller)))
                         (hydrated (macher-agent-pipe--hydrate-base-state st))
                         (names (mapcar #'macher-agent-canonical-tool-name
                                        (macher-agent-transmission-state-tools hydrated))))
                    (expect (length names) :to-equal 2)
                    (expect (member "caller_tool" names) :to-be-truthy)
                    (expect (member "buffer_tool" names) :to-be-truthy)))

                ;; 2. Explicit local suppression (setq-local gptel-tools nil) disables tools and does not resurrect caller tools
                (with-temp-buffer
                  (setq-local gptel-tools nil)
                  (let* ((st (make-macher-agent-transmission-state
                              :target-buffer (current-buffer)
                              :tools (list tool-caller)))
                         (hydrated (macher-agent-pipe--hydrate-base-state st)))
                    (expect (macher-agent-transmission-state-tools hydrated) :to-be nil)))

                ;; 3. When gptel-tools is not buffer-local, caller-provided tools on state are preserved
                (with-temp-buffer
                  (kill-local-variable 'gptel-tools)
                  (let* ((st (make-macher-agent-transmission-state
                              :target-buffer (current-buffer)
                              :tools (list tool-caller)))
                         (hydrated (macher-agent-pipe--hydrate-base-state st))
                         (names (mapcar #'macher-agent-canonical-tool-name
                                        (macher-agent-transmission-state-tools hydrated))))
                    (expect (length names) :to-equal 1)
                    (expect (car names) :to-equal "caller_tool")))))

          ;; --------------------------------------------------------------------------
          ;; A2A-19
          ;; --------------------------------------------------------------------------
          (it "A2A-19: keeps unit idle (not disposed) on staged submit_task_result with nested routing frames"
              (macher-agent-test-with-git-workspace (_root parent-ctx parent-buf)
                                                    (let* ((child-buf (macher-agent-add-subagent "*a2a-19-nested*" nil parent-buf nil parent-ctx))
                                                           (child-ctx (with-current-buffer child-buf macher-agent-persistent-context))
                                                           (outer-task-id "nested-outer-19")
                                                           (inner-task-id "nested-inner-19")
                                                           (outer-result nil)
                                                           (inner-result nil)
                                                           (hook-error nil)
                                                           (recovery-send-called nil)
                                                           (done-entries 0))
                                                      (unwind-protect
                                                          (progn
                                                            (macher-agent-register-task-callback
                                                             outer-task-id (lambda (res) (setq outer-result res)))
                                                            (macher-agent-register-task-callback
                                                             inner-task-id (lambda (res) (setq inner-result res)))
                                                            (with-current-buffer child-buf
                                                              (macher-agent-unit-set-lifecycle child-buf 'task parent-buf)
                                                              (macher-agent-push-routing outer-task-id (buffer-name parent-buf) t)
                                                              (macher-agent-push-routing inner-task-id "*a2a-19-inner-caller*" t)
                                                              (macher-agent-unit-set-state child-buf 'running)
                                                              (add-hook 'gptel-post-response-functions
                                                                        (macher-agent-make-transmit-response-hook
                                                                         (lambda (err) (setq hook-error err)))
                                                                        nil t)
                                                              (let* ((start-m (copy-marker (point-max)))
                                                                     (track-m (copy-marker (point-max) t))
                                                                     (info (list :buffer child-buf
                                                                                 :backend (or gptel-backend
                                                                                              (bound-and-true-p gptel--openai)
                                                                                              (gptel-make-openai "test-openai" :stream nil))
                                                                                 :data (list :messages (vector))
                                                                                 :position start-m
                                                                                 :tracking-marker track-m
                                                                                 :include-tool-results t
                                                                                 :callback #'ignore
                                                                                 :tool-result (list (list nil nil "SUCCESS: Result submitted."))
                                                                                 :tool-use (list (list :id "call_inner_19"
                                                                                                       :name "submit_task_result"
                                                                                                       :result "SUCCESS: Result submitted."))))
                                                                     (fsm (gptel-make-fsm
                                                                           :state 'TOOL
                                                                           :table (copy-alist gptel-send--transitions)
                                                                           :handlers (list (cons 'TRET (list #'gptel--handle-tool-result))
                                                                                           (cons 'DONE (list #'gptel--handle-post-insert
                                                                                                             #'gptel--fsm-last
                                                                                                             (lambda (_f) (setq done-entries (1+ done-entries))))))
                                                                           :info info)))
                                                                (macher-agent-fsm-hijack-transform fsm)
                                                                ;; Stage inner submission while FSM is in TOOL state
                                                                (macher-agent-submit-task-result "Inner-Nested-Answer" nil child-ctx)
                                                                (expect macher-agent-staged-submission :not :to-be nil)
                                                                (expect (macher-agent-unit-state-of child-buf) :to-equal 'deactivating)
                                                                ;; Complete TOOL -> TRET -> DONE transition
                                                                (cl-letf (((symbol-function 'gptel-send)
                                                                           (lambda () (setq recovery-send-called t))))
                                                                  (gptel--fsm-transition fsm))
                                                                (expect done-entries :to-equal 1)
                                                                (expect hook-error :to-be nil)
                                                                (expect recovery-send-called :to-be nil)
                                                                (expect inner-result :not :to-be nil)
                                                                (expect (plist-get (macher-agent-transit-payload-payload inner-result) :payload)
                                                                        :to-equal "Inner-Nested-Answer")
                                                                (expect outer-result :to-be nil)
                                                                (expect macher-agent-staged-submission :to-be nil)
                                                                (expect (length macher-agent-routing-stack) :to-equal 1)
                                                                (expect (plist-get (car macher-agent-routing-stack) :task-id)
                                                                        :to-equal outer-task-id)
                                                                (expect macher-agent-current-task-id :to-equal outer-task-id)
                                                                (expect (macher-agent-unit-state-of child-buf) :to-equal 'idle)
                                                                (expect (macher-agent-session-state (macher-agent-context-session child-ctx))
                                                                        :to-equal :idle)
                                                                (expect (macher-agent-unit-disposed-p child-buf) :to-be nil)
                                                                ;; Direct macher-agent-deliver-staged-submission also preserves outer frame as idle
                                                                (macher-agent-push-routing "nested-inner-19b" "*a2a-19-inner-caller*" t)
                                                                (let ((delivered-second nil))
                                                                  (macher-agent-register-task-callback
                                                                   "nested-inner-19b" (lambda (res) (setq delivered-second res)))
                                                                  (macher-agent-unit-set-state child-buf 'running)
                                                                  (setq-local macher-agent-staged-submission
                                                                              (list :a2a-payload (macher-agent-make-a2a-payload
                                                                                                  :transit-type :subagent-to-parent
                                                                                                  :type 'ARTIFACT_UPDATE
                                                                                                  :task-id "nested-inner-19b"
                                                                                                  :payload (list :payload "Second-Inner"))
                                                                                    :context child-ctx
                                                                                    :suppress t))
                                                                  (macher-agent-deliver-staged-submission child-buf)
                                                                  (expect delivered-second :not :to-be nil)
                                                                  (expect (length macher-agent-routing-stack) :to-equal 1)
                                                                  (expect (macher-agent-unit-state-of child-buf) :to-equal 'idle)
                                                                  (expect (macher-agent-session-state (macher-agent-context-session child-ctx))
                                                                          :to-equal :idle)))))
                                                        (macher-agent-pop-task-callback outer-task-id)
                                                        (macher-agent-pop-task-callback inner-task-id)
                                                        (macher-agent-pop-task-callback "nested-inner-19b")
                                                        (when (buffer-live-p child-buf) (kill-buffer child-buf))))))

          ;; --------------------------------------------------------------------------
          ;; A2A-20
          ;; --------------------------------------------------------------------------
          (it "A2A-20: keeps macher-agent-active-fsm intact across TYPE/TOOL/TRET callbacks until DONE/ERRS/ABRT"
              (macher-agent-test-with-git-workspace (root parent-ctx parent-buf)
                                                    (let* ((macher-agent-evaluate-tool-forms-function #'macher-agent-test-mock-ws-evaluator)
                                                           (saved-global-skills macher-agent-global-skills-alist)
                                                           (orig-known-presets (copy-alist (default-value 'gptel--known-presets)))
                                                           (orig-known-tools (copy-tree (default-value 'gptel--known-tools)))
                                                           (orig-directives (copy-alist (default-value 'gptel-directives)))
                                                           (tool-rel "skills/a2a20-skill/scripts/a2a20_tool.el")
                                                           (skill-rel "skills/a2a20-skill/SKILL.md")
                                                           (tool-abs (expand-file-name tool-rel root))
                                                           (skill-abs (expand-file-name skill-rel root))
                                                           (task-id "a2a-20-task")
                                                           (delivered-result nil)
                                                           (child-buf nil))
                                                      (unwind-protect
                                                          (progn
                                                            (make-directory (file-name-directory tool-abs) t)
                                                            (with-temp-file tool-abs
                                                              (insert "(gptel-make-tool :name \"a2a20_tool\" :description \"A2A20 v1\" :category \"misc\" :args nil :function (lambda () \"v1-result\"))\n"))
                                                            (with-temp-file skill-abs
                                                              (insert "---\nname: a2a20-skill\ndescription: A2A20 skill\nallowed-tools:\n  - a2a20_tool\n---\nA2A20 persona v1.\n"))
                                                            (macher-agent-register-task-callback
                                                             task-id (lambda (res) (setq delivered-result res)))
                                                            (setq child-buf (macher-agent-add-subagent "*a2a-20-worker*" nil parent-buf nil parent-ctx))
                                                            (with-current-buffer child-buf
                                                              (unless (bound-and-true-p macher-agent-mode)
                                                                (macher-agent-mode 1))
                                                              (let ((child-ctx macher-agent-persistent-context))
                                                                (macher-agent-refresh-skills-and-tools child-ctx)
                                                                (setq-local macher-agent-presets '(a2a20-skill))
                                                                (macher-agent-apply-preset '(a2a20-skill))
                                                                (macher-agent-push-routing task-id (buffer-name parent-buf) t)
                                                                (let* ((backend (or gptel-backend
                                                                                    (bound-and-true-p gptel--openai)
                                                                                    (gptel-make-openai "a2a20-openai" :stream nil)))
                                                                       (start-m (copy-marker (point-max)))
                                                                       (track-m (copy-marker (point-max) t))
                                                                       (cb-events nil)
                                                                       (info (list :buffer child-buf
                                                                                   :backend backend
                                                                                   :macher-agent-context child-ctx
                                                                                   :tools (copy-sequence gptel-tools)
                                                                                   :data (list :model "test-model"
                                                                                               :system "A2A20 persona v1."
                                                                                               :tools (gptel--parse-tools backend gptel-tools)
                                                                                               :messages (vector (list :role "user" :content "run")))
                                                                                   :position start-m
                                                                                   :tracking-marker track-m
                                                                                   :include-tool-results t
                                                                                   :callback (lambda (&rest args) (push args cb-events))))
                                                                       (fsm (gptel-make-fsm
                                                                             :state 'TYPE
                                                                             :table (copy-alist gptel-send--transitions)
                                                                             :handlers (list (cons 'TRET (list #'gptel--handle-tool-result))
                                                                                             (cons 'DONE (list #'gptel--handle-post-insert
                                                                                                               #'gptel--fsm-last)))
                                                                             :info info)))
                                                                  (setq-local gptel-backend backend)
                                                                  (macher-agent-fsm-hijack-transform fsm)
                                                                  (expect macher-agent-active-fsm :to-be fsm)

                                                                  ;; 1. Streaming chunk callback in TYPE state preserves active FSM
                                                                  (let ((wrapped-cb (plist-get (gptel-fsm-info fsm) :callback)))
                                                                    (funcall wrapped-cb "chunk-1" (gptel-fsm-info fsm))
                                                                    (expect (caar cb-events) :to-equal "chunk-1")
                                                                    (expect macher-agent-active-fsm :to-be fsm)

                                                                    ;; 2. tool-call callback in TOOL state preserves active FSM
                                                                    (setf (gptel-fsm-state fsm) 'TOOL)
                                                                    (funcall wrapped-cb (cons 'tool-call (list (list nil nil #'ignore)))
                                                                             (gptel-fsm-info fsm))
                                                                    (expect (car (caar cb-events)) :to-equal 'tool-call)
                                                                    (expect macher-agent-active-fsm :to-be fsm)

                                                                    ;; Mid-turn script edit still sees macher-agent-active-fsm and updates FSM :tools
                                                                    (with-temp-file tool-abs
                                                                      (insert "(gptel-make-tool :name \"a2a20_tool\" :description \"A2A20 v2\" :category \"misc\" :args nil :function (lambda () \"v2-result\"))\n"))
                                                                    (run-hook-with-args 'macher-agent-context-mutated-hook tool-rel child-ctx)
                                                                    (let ((fsm-tool (cl-find-if (lambda (tl) (equal (gptel-tool-name tl) "a2a20_tool"))
                                                                                                (plist-get (gptel-fsm-info fsm) :tools))))
                                                                      (expect fsm-tool :not :to-be nil)
                                                                      (expect (gptel-tool-description fsm-tool) :to-equal "A2A20 v2"))

                                                                    ;; submit_task_result still sees macher-agent-active-fsm in TOOL state and stages
                                                                    (let ((submit-res (macher-agent-submit-task-result "A2A20-Final" nil child-ctx)))
                                                                      (expect submit-res :to-equal "SUCCESS: Result submitted.")
                                                                      (expect macher-agent-staged-submission :not :to-be nil)
                                                                      (expect delivered-result :to-be nil))

                                                                    ;; 3. tool-result callback in TRET state preserves active FSM
                                                                    (let ((inf (copy-sequence (gptel-fsm-info fsm))))
                                                                      (setq inf (plist-put inf :tool-use
                                                                                           (list (list :id "call_a2a20"
                                                                                                       :name "submit_task_result"
                                                                                                       :result "SUCCESS: Result submitted."))))
                                                                      (setq inf (plist-put inf :tool-result
                                                                                           (list (list nil nil "SUCCESS: Result submitted."))))
                                                                      (setf (gptel-fsm-info fsm) inf))
                                                                    (setf (gptel-fsm-state fsm) 'TRET)
                                                                    (funcall wrapped-cb (cons 'tool-result (list (list nil nil "SUCCESS: Result submitted.")))
                                                                             (gptel-fsm-info fsm))
                                                                    (expect (car (caar cb-events)) :to-equal 'tool-result)
                                                                    (expect macher-agent-active-fsm :to-be fsm)

                                                                    ;; 4. Transitioning TRET -> DONE delivers staged submission and clears active FSM
                                                                    (gptel--fsm-transition fsm)
                                                                    (expect (gptel-fsm-state fsm) :to-equal 'DONE)
                                                                    (expect macher-agent-active-fsm :to-be nil)
                                                                    (expect delivered-result :not :to-be nil)
                                                                    (expect (plist-get (macher-agent-transit-payload-payload delivered-result) :payload)
                                                                            :to-equal "A2A20-Final")

                                                                    ;; 5. Direct callback in DONE/ERRS/ABRT clears matching active FSM only
                                                                    (setq-local macher-agent-active-fsm fsm)
                                                                    (setf (gptel-fsm-state fsm) 'ERRS)
                                                                    (funcall wrapped-cb nil (gptel-fsm-info fsm))
                                                                    (expect macher-agent-active-fsm :to-be nil)

                                                                    (setq-local macher-agent-active-fsm fsm)
                                                                    (setf (gptel-fsm-state fsm) 'ABRT)
                                                                    (funcall wrapped-cb 'abort (gptel-fsm-info fsm))
                                                                    (expect macher-agent-active-fsm :to-be nil)

                                                                    (let ((other-fsm (gptel-make-fsm :state 'WAIT)))
                                                                      (setq-local macher-agent-active-fsm other-fsm)
                                                                      (setf (gptel-fsm-state fsm) 'DONE)
                                                                      (funcall wrapped-cb t (gptel-fsm-info fsm))
                                                                      (expect macher-agent-active-fsm :to-be other-fsm)))))))
                                                        (macher-agent-pop-task-callback task-id)
                                                        (setq macher-agent-global-skills-alist saved-global-skills)
                                                        (set-default 'gptel--known-presets orig-known-presets)
                                                        (set-default 'gptel--known-tools orig-known-tools)
                                                        (set-default 'gptel-directives orig-directives)
                                                        (cl-remprop 'a2a20-skill 'macher-agent-preset-meta)
                                                        (when (buffer-live-p child-buf) (kill-buffer child-buf))))))

          ;; --------------------------------------------------------------------------
          ;; A2A-21
          ;; --------------------------------------------------------------------------
          (it "A2A-21: scopes nested gptel-post-response-functions hooks by task-id so inner completion preserves outer hook"
              (macher-agent-test-with-git-workspace (_root parent-ctx parent-buf)
                                                    (let* ((worker-buf (macher-agent-add-subagent "*a2a-21-persistent*" nil parent-buf nil parent-ctx))
                                                           (outer-id "a2a-21-outer")
                                                           (inner-id "a2a-21-inner")
                                                           (inner-sync-id "a2a-21-inner-sync")
                                                           (outer-hook nil)
                                                           (inner-hook nil)
                                                           (outer-err nil)
                                                           (inner-err nil)
                                                           (inner-sync-err nil)
                                                           (outer-res nil)
                                                           (inner-res nil)
                                                           (inner-sync-res nil)
                                                           (recovery-sends 0))
                                                      (unwind-protect
                                                          (progn
                                                            (macher-agent-register-task-callback
                                                             outer-id (lambda (r) (setq outer-res r)))
                                                            (macher-agent-register-task-callback
                                                             inner-id (lambda (r) (setq inner-res r)))
                                                            (macher-agent-register-task-callback
                                                             inner-sync-id (lambda (r) (setq inner-sync-res r)))
                                                            (with-current-buffer worker-buf
                                                              (macher-agent-unit-set-lifecycle worker-buf 'session)
                                                              ;; 1. Outer task transmits and installs outer hook
                                                              (macher-agent-push-routing outer-id (buffer-name parent-buf) t)
                                                              (cl-letf (((symbol-function 'gptel-send)
                                                                         (lambda ()
                                                                           (insert "\nAssistant: outer working...\n"))))
                                                                (macher-agent-gptel-transmit
                                                                 (make-macher-agent-task-context :target-buffer worker-buf :task-id outer-id)
                                                                 (list :on-error (lambda (e) (setq outer-err e)))))
                                                              (setq outer-hook (car gptel-post-response-functions))
                                                              (expect (functionp outer-hook) :to-be t)

                                                              ;; 2. Staged inner submission belonging to inner-id removes inner-hook only
                                                              (macher-agent-push-routing inner-id "*a2a-21-inner-parent*" t)
                                                              (cl-letf (((symbol-function 'gptel-send)
                                                                         (lambda ()
                                                                           (insert "\nAssistant: inner staged...\n"))))
                                                                (macher-agent-gptel-transmit
                                                                 (make-macher-agent-task-context :target-buffer worker-buf :task-id inner-id)
                                                                 (list :on-error (lambda (e) (setq inner-err e)))))
                                                              (setq inner-hook
                                                                    (cl-find-if (lambda (fn)
                                                                                  (and (functionp fn)
                                                                                       (not (eq fn outer-hook))
                                                                                       (not (eq fn #'macher-agent-unit-post-response))))
                                                                                gptel-post-response-functions))
                                                              (expect (functionp inner-hook) :to-be t)
                                                              (setq-local macher-agent-staged-submission
                                                                          (list :a2a-payload (macher-agent-make-a2a-payload
                                                                                              :transit-type :subagent-to-parent
                                                                                              :type 'ARTIFACT_UPDATE
                                                                                              :task-id inner-id
                                                                                              :payload (list :payload "Inner-Staged"))
                                                                                :context macher-agent-persistent-context
                                                                                :suppress t
                                                                                :task-id inner-id))
                                                              (cl-letf (((symbol-function 'gptel-send)
                                                                         (lambda () (setq recovery-sends (1+ recovery-sends)))))
                                                                (run-hook-with-args 'gptel-post-response-functions (point-min) (point-max)))
                                                              (expect (memq inner-hook gptel-post-response-functions) :to-be nil)
                                                              (expect (memq outer-hook gptel-post-response-functions) :not :to-be nil)
                                                              (expect inner-res :not :to-be nil)
                                                              (expect outer-res :to-be nil)
                                                              (expect recovery-sends :to-equal 0)
                                                              (expect outer-err :to-be nil)
                                                              (expect inner-err :to-be nil)
                                                              (expect macher-agent-current-task-id :to-equal outer-id)
                                                              (setq-local macher-agent-staged-submission nil)

                                                              ;; 3. Synchronous inner submission removes a newly installed inner-hook while keeping outer-hook
                                                              (macher-agent-push-routing inner-sync-id "*a2a-21-inner-parent*" t)
                                                              (cl-letf (((symbol-function 'gptel-send)
                                                                         (lambda ()
                                                                           (insert "\nAssistant: inner sync...\n")
                                                                           (macher-agent-submit-task-result "Inner-Sync" nil macher-agent-persistent-context)
                                                                           (run-hook-with-args 'gptel-post-response-functions (point-min) (point-max)))))
                                                                (macher-agent-gptel-transmit
                                                                 (make-macher-agent-task-context :target-buffer worker-buf :task-id inner-sync-id)
                                                                 (list :on-error (lambda (e) (setq inner-sync-err e)))))
                                                              (expect inner-sync-res :not :to-be nil)
                                                              (expect inner-sync-err :to-be nil)
                                                              (expect outer-res :to-be nil)
                                                              (expect outer-err :to-be nil)
                                                              (expect (memq outer-hook gptel-post-response-functions) :not :to-be nil)
                                                              (expect (length (cl-remove-if-not
                                                                               (lambda (fn)
                                                                                 (and (functionp fn)
                                                                                      (not (eq fn #'macher-agent-unit-post-response))))
                                                                               gptel-post-response-functions))
                                                                      :to-equal 1)
                                                              (expect macher-agent-current-task-id :to-equal outer-id)

                                                              ;; 4. Outer task finishes via submit_task_result -> outer-hook removes itself cleanly
                                                              (macher-agent-submit-task-result "Outer-Done" nil macher-agent-persistent-context)
                                                              (run-hook-with-args 'gptel-post-response-functions (point-min) (point-max))
                                                              (expect outer-res :not :to-be nil)
                                                              (expect (memq outer-hook gptel-post-response-functions) :to-be nil)))
                                                        (macher-agent-pop-task-callback outer-id)
                                                        (macher-agent-pop-task-callback inner-id)
                                                        (macher-agent-pop-task-callback inner-sync-id)
                                                        (when (buffer-live-p worker-buf) (kill-buffer worker-buf))))))

          ;; --------------------------------------------------------------------------
          ;; A2A-22
          ;; --------------------------------------------------------------------------
          (it "A2A-22: synchronous submit_task_result pops routing and updates session state before a2a-dispatch so re-delegation succeeds"
              (macher-agent-test-with-git-workspace (_root parent-ctx parent-buf)
                                                    (let* ((worker-buf (macher-agent-add-subagent "*a2a-22-persistent*" nil parent-buf nil parent-ctx))
                                                           (worker-ctx (with-current-buffer worker-buf macher-agent-persistent-context))
                                                           (t1-seen-state nil)
                                                           (t1-seen-stack-len nil)
                                                           (t2-res nil)
                                                           (t1-res nil)
                                                           (nested-outer-id "a2a-22-outer")
                                                           (nested-t1-id "a2a-22-nested-t1")
                                                           (nested-t2-id "a2a-22-nested-t2")
                                                           (nested-seen-state nil)
                                                           (nested-seen-finished :unset)
                                                           (nested-t2-delivered nil))
                                                      (unwind-protect
                                                          (with-current-buffer parent-buf
                                                            (with-current-buffer worker-buf
                                                              (macher-agent-unit-set-lifecycle worker-buf 'session)
                                                              (macher-agent-unit-set-state worker-buf 'idle))
                                                            ;; 1. Synchronous re-delegation from task-1's parent callback onto the same persistent worker
                                                            (let ((turn 0))
                                                              (cl-letf (((symbol-function 'gptel-send)
                                                                         (lambda ()
                                                                           (setq turn (1+ turn))
                                                                           (let ((ans (format "Answer-%d" turn))
                                                                                 (beg (point-max)))
                                                                             (goto-char (point-max))
                                                                             (insert (format "\n%s\n" ans))
                                                                             (macher-agent-submit-task-result ans nil macher-agent-persistent-context)
                                                                             (run-hook-with-args 'gptel-post-response-functions beg (point-max))))))
                                                                (macher-agent-delegate-tasks
                                                                 (vector (list :buffer_name "*a2a-22-persistent*"
                                                                               :instructions "Run task 1"))
                                                                 (lambda (r1)
                                                                   (setq t1-res r1)
                                                                   (with-current-buffer worker-buf
                                                                     (setq t1-seen-state (macher-agent-unit-state-of worker-buf))
                                                                     (setq t1-seen-stack-len (length macher-agent-routing-stack)))
                                                                   (macher-agent-delegate-tasks
                                                                    (vector (list :buffer_name "*a2a-22-persistent*"
                                                                                  :instructions "Run task 2"))
                                                                    (lambda (r2) (setq t2-res r2))
                                                                    parent-ctx))
                                                                 parent-ctx)))
                                                            (macher-agent-test-wait-until (lambda () (and t1-res t2-res)) 5.0)
                                                            (expect t1-seen-state :to-equal 'idle)
                                                            (expect t1-seen-stack-len :to-equal 0)
                                                            (expect t1-res :to-match "Answer-1")
                                                            (expect t2-res :to-match "Answer-2")
                                                            (expect (buffer-live-p worker-buf) :to-be t)
                                                            (with-current-buffer worker-buf
                                                              (expect (macher-agent-unit-lifecycle-of worker-buf) :to-equal 'session)
                                                              (expect (macher-agent-unit-disposed-p worker-buf) :to-be nil)
                                                              (expect macher-agent-routing-stack :to-be nil)
                                                              (expect macher-agent-current-task-id :to-be nil))

                                                            ;; 2. Nested outer routing frame present: callback sees idle,
                                                            ;;    and synchronous re-delegation's new routing frame is not popped by the returning call
                                                            (macher-agent-register-task-callback
                                                             nested-t1-id
                                                             (lambda (_p1)
                                                               (with-current-buffer worker-buf
                                                                 (setq nested-seen-state (macher-agent-unit-state-of worker-buf))
                                                                 (setq nested-seen-finished (macher-agent-unit-disposed-p worker-buf))
                                                                 (macher-agent-push-routing nested-t2-id (buffer-name parent-buf) t))))
                                                            (macher-agent-register-task-callback
                                                             nested-t2-id
                                                             (lambda (p2) (setq nested-t2-delivered p2)))
                                                            (with-current-buffer worker-buf
                                                              (macher-agent-push-routing nested-outer-id (buffer-name parent-buf) t)
                                                              (macher-agent-push-routing nested-t1-id (buffer-name parent-buf) t)
                                                              (macher-agent-unit-set-state worker-buf 'running)
                                                              (macher-agent-submit-task-result "Nested-Sync-1" nil worker-ctx)
                                                              (expect nested-seen-state :to-equal 'idle)
                                                              (expect nested-seen-finished :to-be nil)
                                                              (expect (length macher-agent-routing-stack) :to-equal 2)
                                                              (expect (plist-get (car macher-agent-routing-stack) :task-id)
                                                                      :to-equal nested-t2-id)
                                                              (expect macher-agent-current-task-id :to-equal nested-t2-id)
                                                              ;; Submitting nested-t2-id now delivers nested-t2-delivered and leaves outer frame
                                                              (macher-agent-submit-task-result "Nested-Sync-2" nil worker-ctx)
                                                              (expect nested-t2-delivered :not :to-be nil)
                                                              (expect (length macher-agent-routing-stack) :to-equal 1)
                                                              (expect (plist-get (car macher-agent-routing-stack) :task-id)
                                                                      :to-equal nested-outer-id)))
                                                        (macher-agent-pop-task-callback nested-outer-id)
                                                        (macher-agent-pop-task-callback nested-t1-id)
                                                        (macher-agent-pop-task-callback nested-t2-id)
                                                        (when (buffer-live-p worker-buf) (kill-buffer worker-buf))))))

          ;; --------------------------------------------------------------------------
          ;; A2A-23
          ;; --------------------------------------------------------------------------
          (it "A2A-23: delegates server-tools skill with Path B shim + submit_task_result and supports direct plain-text submit for toolless prose subagents"
              (require 'gptel-gemini)
              (macher-agent-test-with-git-workspace (_root parent-ctx parent-buf)
                                                    (let* ((saved-global-skills macher-agent-global-skills-alist)
                                                           (saved-skill-dirs macher-agent-skill-directories)
                                                           (saved-server-reg (copy-hash-table macher-agent-server-tools-registry))
                                                           (orig-known-presets (copy-alist (default-value 'gptel--known-presets)))
                                                           (orig-known-tools (copy-tree (default-value 'gptel--known-tools)))
                                                           (orig-directives (copy-alist (default-value 'gptel-directives)))
                                                           (ext-skills-dir (make-temp-file "a2a23-ext-skills-" t))
                                                           (gptel--known-backends nil)
                                                           (gemini (gptel-make-gemini "A2A23Gemini" :models '(gemini-flash-latest) :stream nil))
                                                           (captured-info nil)
                                                           (send-count 0)
                                                           (delegated-result nil))
                                                      (unwind-protect
                                                          (progn
                                                            (make-directory (expand-file-name "google-search" ext-skills-dir) t)
                                                            (with-temp-file (expand-file-name "google-search/SKILL.md" ext-skills-dir)
                                                              (insert "---\n"
                                                                      "name: google-search\n"
                                                                      "description: Grounds responses in live Google Search via Path B shim.\n"
                                                                      "model: gemini-flash-latest\n"
                                                                      "exclusive: true\n"
                                                                      "server-tools: [google_search]\n"
                                                                      "---\n"
                                                                      "Ground answers in live Google Search results.\n"))
                                                            (setq macher-agent-skill-directories (list ext-skills-dir))
                                                            (macher-agent-initialize-skills nil)

                                                            (with-current-buffer parent-buf
                                                              (markdown-mode)
                                                              (gptel-mode 1)
                                                              (macher-agent-mode 1)
                                                              (macher-agent-refresh-skills-and-tools parent-ctx)
                                                              ;; 1. Delegated server-tools skill gets Path B google_search + submit_task_result
                                                              (cl-letf (((symbol-function 'gptel-send)
                                                                         (lambda ()
                                                                           (setq send-count (1+ send-count))
                                                                           (let ((dry-fsm (gptel-request nil
                                                                                            :dry-run t
                                                                                            :stream nil
                                                                                            :transforms gptel-prompt-transform-functions)))
                                                                             (setq captured-info (gptel-fsm-info dry-fsm)))
                                                                           (let ((beg (point-max))
                                                                                 (tid macher-agent-current-task-id)
                                                                                 (ctx macher-agent-persistent-context))
                                                                             (goto-char beg)
                                                                             (insert "Grounded result: Arsenal 1-0 Hull City (Martin Odegaard).\n")
                                                                             (put-text-property beg (point) 'gptel 'response)
                                                                             (macher-agent-submit-task-result
                                                                              "Grounded result: Arsenal 1-0 Hull City (Martin Odegaard)."
                                                                              tid ctx)
                                                                             (run-hook-with-args 'gptel-post-response-functions beg (point-max))))))
                                                                (macher-agent-delegate-tasks
                                                                 (vector (list :buffer_name "*a2a-23-search*"
                                                                               :presets ["google-search"]
                                                                               :instructions "Find the Arsenal vs Hull City result."))
                                                                 (lambda (res) (setq delegated-result res))
                                                                 parent-ctx)))

                                                            (macher-agent-test-wait-until
                                                             (lambda ()
                                                               (and delegated-result
                                                                    (null (get-buffer "*a2a-23-search*"))))
                                                             5.0)
                                                            (expect send-count :to-equal 1)
                                                            (expect captured-info :not :to-be nil)
                                                            (expect (plist-get captured-info :backend) :to-equal gemini)
                                                            (expect (plist-get captured-info :model) :to-equal 'gemini-flash-latest)
                                                            (expect (plist-get captured-info :request-params) :to-be nil)
                                                            (let ((tnames (mapcar #'gptel-tool-name (plist-get captured-info :tools))))
                                                              (expect tnames :to-contain "google_search")
                                                              (expect tnames :to-contain "submit_task_result"))
                                                            (expect (plist-get captured-info :system) :to-match "submit_task_result")
                                                            (let ((flat (if (stringp delegated-result)
                                                                            delegated-result
                                                                          (string-join (append delegated-result nil) "\n"))))
                                                              (expect flat :to-match "Arsenal 1-0 Hull City"))
                                                            (expect (get-buffer "*a2a-23-search*") :to-be nil)

                                                            ;; 2. Legitimately toolless prose subagent (gptel-use-tools nil) completes on plain text via direct-task-submit
                                                            (let ((prose-info nil)
                                                                  (prose-sends 0)
                                                                  (prose-res nil))
                                                              (with-current-buffer parent-buf
                                                                (let ((gptel-use-tools nil))
                                                                  (cl-letf (((symbol-function 'gptel-send)
                                                                             (lambda ()
                                                                               (setq prose-sends (1+ prose-sends))
                                                                               (setq-local gptel-use-tools nil)
                                                                               (let ((dry-fsm (gptel-request nil
                                                                                                :dry-run t
                                                                                                :stream nil
                                                                                                :transforms gptel-prompt-transform-functions)))
                                                                                 (setq prose-info (gptel-fsm-info dry-fsm)))
                                                                               (let ((beg (point-max)))
                                                                                 (goto-char beg)
                                                                                 (insert "Direct prose answer: 42.\n")
                                                                                 (put-text-property beg (point) 'gptel 'response)
                                                                                 (run-hook-with-args 'gptel-post-response-functions beg (point-max))))))
                                                                    (macher-agent-delegate-tasks
                                                                     (vector (list :buffer_name "*a2a-23-prose*"
                                                                                   :instructions "Reply in plain prose."))
                                                                     (lambda (res) (setq prose-res res))
                                                                     parent-ctx))))
                                                              (macher-agent-test-wait-until
                                                               (lambda ()
                                                                 (and prose-res
                                                                      (null (get-buffer "*a2a-23-prose*"))))
                                                               5.0)
                                                              (expect prose-sends :to-equal 1)
                                                              (expect (plist-get prose-info :system) :not :to-match "submit_task_result")
                                                              (expect (if (stringp prose-res)
                                                                          prose-res
                                                                        (string-join (append prose-res nil) "\n"))
                                                                      :to-match "Direct prose answer: 42")
                                                              (expect (get-buffer "*a2a-23-prose*") :to-be nil)))
                                                        (setq macher-agent-global-skills-alist saved-global-skills)
                                                        (setq macher-agent-skill-directories saved-skill-dirs)
                                                        (setq macher-agent-server-tools-registry saved-server-reg)
                                                        (set-default 'gptel--known-presets orig-known-presets)
                                                        (set-default 'gptel--known-tools orig-known-tools)
                                                        (set-default 'gptel-directives orig-directives)
                                                        (cl-remprop 'google-search 'macher-agent-preset-meta)
                                                        (when (get-buffer "*a2a-23-search*")
                                                          (kill-buffer "*a2a-23-search*"))
                                                        (when (get-buffer "*a2a-23-prose*")
                                                          (kill-buffer "*a2a-23-prose*"))
                                                        (when (and ext-skills-dir (file-directory-p ext-skills-dir))
                                                          (ignore-errors (delete-directory ext-skills-dir t)))))))

          ;; --------------------------------------------------------------------------
          ;; A2A-24
          ;; --------------------------------------------------------------------------
          (it "A2A-24: skip-clone re-delegation aligns gptel--preset with updated :presets"
              (macher-agent-test-with-git-workspace (_root parent-ctx parent-buf)
                                                    (let* ((orig-known-presets (copy-alist (default-value 'gptel--known-presets)))
                                                           (orig-directives (copy-alist (default-value 'gptel-directives)))
                                                           (worker-buf nil))
                                                      (unwind-protect
                                                          (progn
                                                            (gptel-make-preset 'a2a24-alpha
                                                              :description "Alpha preset"
                                                              :system "Alpha prompt.")
                                                            (gptel-make-preset 'a2a24-beta
                                                              :description "Beta preset"
                                                              :system "Beta prompt.")
                                                            (with-current-buffer parent-buf
                                                              (setq-local gptel--known-presets (copy-alist (default-value 'gptel--known-presets)))
                                                              (setq-local gptel-directives (copy-alist (default-value 'gptel-directives))))
                                                            (setq worker-buf (macher-agent-add-subagent "*a2a-24-worker*" '(a2a24-alpha) parent-buf nil parent-ctx))
                                                            (with-current-buffer worker-buf
                                                              (expect gptel--preset :to-equal 'a2a24-alpha)
                                                              (expect macher-agent-presets :to-equal '(a2a24-alpha)))
                                                            (macher-agent-init-subagent-state
                                                             worker-buf "a2a24-task-2" (list :presets ["a2a24-beta"]) parent-ctx t)
                                                            (with-current-buffer worker-buf
                                                              (expect macher-agent-presets :to-equal '("a2a24-beta"))
                                                              (expect gptel--preset :to-equal 'a2a24-beta))
                                                            (macher-agent-init-subagent-state
                                                             worker-buf "a2a24-task-3" (list :presets ["a2a24-unknown"]) parent-ctx t)
                                                            (with-current-buffer worker-buf
                                                              (expect gptel--preset :to-be nil)))
                                                        (set-default 'gptel--known-presets orig-known-presets)
                                                        (set-default 'gptel-directives orig-directives)
                                                        (when (buffer-live-p worker-buf)
                                                          (kill-buffer worker-buf))))))

  (it "A2A-25: reaping a waiting subagent clears its wake callback and guards deleted buffer"
    (macher-agent-test-with-git-workspace (_root parent-ctx parent-buf)
      (let* ((child-buf (macher-agent-add-subagent "*a2a25-child*" nil parent-buf nil parent-ctx))
             (child-name (buffer-name child-buf))
             (wake-result nil))
        (unwind-protect
            (progn
              (with-current-buffer child-buf
                (macher-agent-wait-for-peer-message
                 (lambda (msg) (setq wake-result msg))
                 (macher-agent-resolve-context child-buf)))
              (expect (macher-agent-get-wake-callback child-name) :to-be-truthy)
              (let ((stale-cb (macher-agent-get-wake-callback child-name)))
                (macher-agent-remove-active-subagent-registries child-buf)
                (expect (macher-agent-get-wake-callback child-name) :to-be nil)
                (kill-buffer child-buf)
                ;; Invoking stale callback after buffer kill must not signal Selecting deleted buffer
                (funcall stale-cb "late message")
                (expect wake-result :to-match "closed before message delivery")))
          (when (buffer-live-p child-buf)
            (kill-buffer child-buf))))))

  (it "A2A-26: a2a-dispatch isolates pipeline errors per payload into error-payload"
    (macher-agent-test-with-git-workspace (_root parent-ctx parent-buf)
      (let ((final-res nil)
            (macher-agent-a2a-pipeline-functions
             (list (lambda (_state) (error "Simulated pipeline crash")))))
        (with-current-buffer parent-buf
          (macher-agent-a2a-dispatch
           (list (macher-agent-make-a2a-payload
                  :transit-type :root-to-subagent
                  :type 'TASK_DELEGATION
                  :task-id "a2a26-task-1"
                  :target-buffer "*a2a26-w1*"
                  :parent-context parent-ctx
                  :payload (list :instructions "work")
                  :metadata (list :buffer_name "*a2a26-w1*")))
           (lambda (res) (setq final-res res))
           parent-ctx))
        (expect (vectorp final-res) :to-be t)
        (expect (plist-get (aref final-res 0) :status) :to-equal 'error)
        (expect (plist-get (aref final-res 0) :error) :to-match "Simulated pipeline crash"))))

  (it "A2A-27: :lifetime parent-turn keeps subagent alive across rounds and reaps on parent sweep"
    (macher-agent-test-with-git-workspace (_root parent-ctx parent-buf)
      (let* ((sticky-buf nil)
             (oneshot-buf nil)
             (orig-tx (symbol-function 'macher-agent-gptel-transmit)))
        (unwind-protect
            (cl-letf (((symbol-function 'macher-agent-gptel-transmit)
                       (lambda (tctx _cbs)
                         (let* ((b (macher-agent-task-context-target-buffer tctx))
                                (tid (macher-agent-task-context-task-id tctx)))
                           (with-current-buffer b
                             (setq-local macher-agent-current-task-id tid)
                             (macher-agent-submit-direct-task-result
                              b (format "reply:%s" (buffer-name b)) tid
                              (macher-agent-resolve-context b))
                             (macher-agent-unit-on-turn-end b 'DONE))))))
              (let ((r1 nil) (r2 nil))
                (with-current-buffer parent-buf
                  (macher-agent-delegate-tasks
                   (vector (list :buffer_name "*a2a27-sticky*"
                                 :lifetime "parent-turn"
                                 :instructions "step 1")
                           (list :buffer_name "*a2a27-oneshot*"
                                 :lifetime "task"
                                 :instructions "one shot"))
                   (lambda (res) (setq r1 res))
                   parent-ctx t))
                (setq sticky-buf (get-buffer "*a2a27-sticky*")
                      oneshot-buf (get-buffer "*a2a27-oneshot*"))
                (sleep-for 0.05)
                ;; One-shot task buffer reaped immediately; parent-turn buffer survives!
                (expect (and oneshot-buf (buffer-live-p oneshot-buf)) :to-be nil)
                (expect (and sticky-buf (buffer-live-p sticky-buf)) :to-be-truthy)
                (expect (macher-agent-unit-lifecycle-of sticky-buf) :to-equal 'parent-turn)
                (expect (macher-agent-unit-persistent-p sticky-buf) :to-be t)
                ;; Round 2 reuses the same buffer and preserves Round 1 text + context
                (let ((ctx-round1 (buffer-local-value 'macher-agent-persistent-context sticky-buf)))
                  (with-current-buffer parent-buf
                    (macher-agent-delegate-tasks
                     (vector (list :buffer_name "*a2a27-sticky*"
                                   :instructions "step 2"))
                     (lambda (res) (setq r2 res))
                     parent-ctx t))
                  (sleep-for 0.05)
                  (expect (buffer-live-p sticky-buf) :to-be-truthy)
                  (expect (buffer-local-value 'macher-agent-persistent-context sticky-buf) :to-be ctx-round1)
                  (expect (with-current-buffer sticky-buf (buffer-string)) :to-match "step 1")
                  (expect (with-current-buffer sticky-buf (buffer-string)) :to-match "step 2"))
                ;; Parent finishing turn sweeps parent-turn children with force-terminal = t
                (macher-agent-sweep-subagents (buffer-name parent-buf) t)
                (sleep-for 0.05)
                (expect (buffer-live-p sticky-buf) :to-be nil)))
          (ignore orig-tx)
          (when (and sticky-buf (buffer-live-p sticky-buf)) (kill-buffer sticky-buf))
          (when (and oneshot-buf (buffer-live-p oneshot-buf)) (kill-buffer oneshot-buf))))))

  (it "A2A-28: trigger-buffer handles wake, single-string steer with post fallback, idle insert, and hook/timer lifecycle"
    (macher-agent-test-with-git-workspace (_root _ctx chat-buf)
      (let* ((woken-msg nil)
             (sent-count 0)
             (test-hook nil)
             (hook-buf (generate-new-buffer "*a2a28-local-hook*")))
        (unwind-protect
            (progn
              (with-current-buffer chat-buf
                (setq-local gptel-mode t))
              ;; 1. Wake waiter via wait_for_message (deferred event-loop wake)
              (with-current-buffer chat-buf
                (macher-agent-wait-for-peer-message
                 (lambda (m) (setq woken-msg m))
                 (macher-agent-resolve-context chat-buf)))
              (expect (macher-agent-trigger-buffer (buffer-name chat-buf) "wake-ping")
                      :to-equal :woke-waiter)
              (macher-agent-test-wait-until (lambda () woken-msg) 2.0)
              (expect woken-msg :to-match "wake-ping")

              ;; 2. Busy FSM steering stores single string (never list) and installs :post fallback
              (let* ((fake-info (list :buffer chat-buf :steering-message nil :post nil))
                     (fake-fsm (gptel-make-fsm :state 'TYPE :info fake-info)))
                (cl-letf (((symbol-function 'macher-agent--live-fsm-for-buffer)
                           (lambda (_b) fake-fsm)))
                  (expect (macher-agent-trigger-buffer chat-buf "steer-1") :to-equal :steered-fsm)
                  (expect (macher-agent-trigger-buffer chat-buf "steer-2") :to-equal :steered-fsm)
                  (expect (plist-get fake-info :steering-message) :to-equal "steer-1\nsteer-2")
                  (expect (length (plist-get fake-info :post)) :to-equal 1)))

              ;; 3. Idle prompt insertion and deferred send
              (cl-letf (((symbol-function 'macher-agent--live-fsm-for-buffer) (lambda (_b) nil))
                        ((symbol-function 'macher-agent-send) (lambda () (cl-incf sent-count))))
                (expect (macher-agent-trigger-buffer chat-buf "hello idle" :auto-send nil)
                        :to-equal :prompt-inserted)
                (expect (with-current-buffer chat-buf (buffer-string)) :to-match "hello idle")
                (expect (macher-agent-trigger-buffer chat-buf "hello send" :auto-send t :defer-send nil)
                        :to-equal :prompt-sent)
                (expect sent-count :to-equal 1))

              ;; 4. Subagent without active task-id skips idle send
              (with-current-buffer chat-buf
                (macher-agent-unit-set-lifecycle chat-buf 'task)
                (setq-local macher-agent-current-task-id nil))
              (cl-letf (((symbol-function 'macher-agent--live-fsm-for-buffer) (lambda (_b) nil)))
                (expect (macher-agent-trigger-buffer chat-buf "should skip")
                        :to-equal :skipped-subagent-idle))
              (with-current-buffer chat-buf
                (macher-agent-unit-set-lifecycle chat-buf 'session))

              ;; 5. Hook attach/detach + local kill-buffer cleanup + scheduled timer register/cancel
              (with-current-buffer hook-buf
                (macher-agent-attach-hook-trigger 'test-hook (buffer-name chat-buf) "from-hook" :auto-send nil :local t)
                (expect (gethash (list :hook 'test-hook (buffer-name chat-buf) hook-buf) macher-agent--triggers)
                        :to-be-truthy))
              (kill-buffer hook-buf)
              (expect (gethash (list :hook 'test-hook (buffer-name chat-buf) hook-buf) macher-agent--triggers)
                      :to-be nil)
              (let ((tmr (macher-agent-schedule-trigger 'a2a28-test (buffer-name chat-buf) "tick" 3600 :repeat 86400)))
                (expect (timerp tmr) :to-be t)
                (expect (macher-agent-cancel-trigger 'a2a28-test) :to-be t)
                (expect (gethash (list :timer 'a2a28-test) macher-agent--triggers) :to-be nil)))
          (when (buffer-live-p hook-buf) (kill-buffer hook-buf))
          (macher-agent-cancel-trigger 'a2a28-test)))))

  (it "A2A-29: schedule-trigger rolls past clock strings to future and insert-at-prompt inserts above Local Variables footer"
    (macher-agent-test-with-git-workspace (_root _ctx chat-buf)
      (let* ((ref-now (encode-time (list 0 15 7 14 12 2026 nil -1 nil)))
             (next-mid (macher-agent--resolve-schedule-time "00:00" 86400 ref-now))
             (same-day (macher-agent--resolve-schedule-time "23:30" 86400 ref-now))
             (next-hr (macher-agent--resolve-schedule-time "00:00" 3600 ref-now))
             (fired-early nil)
             (send-point nil)
             (footer-pos-at-send nil))
        (unwind-protect
            (progn
              ;; 1. Past clock string rolls to next day; future clock string stays today
              (expect (time-less-p ref-now next-mid) :to-be-truthy)
              (expect (format-time-string "%Y-%m-%d %H:%M" next-mid) :to-equal "2026-12-15 00:00")
              (expect (format-time-string "%Y-%m-%d %H:%M" same-day) :to-equal "2026-12-14 23:30")
              (expect (format-time-string "%Y-%m-%d %H:%M" next-hr) :to-equal "2026-12-14 08:00")
              (expect (macher-agent--resolve-schedule-time "2 hours" 86400 ref-now) :to-equal "2 hours")
              (expect (macher-agent--resolve-schedule-time 60 86400 ref-now) :to-equal 60)

              ;; 2. Live schedule-trigger for "00:00" schedules in future and does not fire immediately
              (let ((tmr (macher-agent-schedule-trigger
                          'a2a29-midnight (buffer-name chat-buf)
                          (lambda () (setq fired-early t) "midnight")
                          "00:00" :repeat 86400)))
                (sleep-for 0.05)
                (expect fired-early :to-be nil)
                (expect (time-less-p (current-time) (timer--time tmr)) :to-be-truthy)
                (expect (macher-agent-list-triggers) :to-match "a2a29-midnight")
                (macher-agent-cancel-trigger 'a2a29-midnight))

              ;; 3. insert-at-prompt places text at trailing ### prompt ABOVE bounds & Local Variables footer
              (with-current-buffer chat-buf
                (markdown-mode)
                (setq-local gptel-mode t)
                (erase-buffer)
                (insert "### Prior turn\n\nPrior reply.\n\n### \n\n"
                        "<!-- macher-agent-gptel-bounds: ((response (17 29))) -->\n"
                        "<!-- Local Variables: -->\n"
                        "<!-- gptel--preset: default -->\n"
                        "<!-- End: -->\n"))
              (cl-letf (((symbol-function 'macher-agent--live-fsm-for-buffer) (lambda (_b) nil))
                        ((symbol-function 'gptel-prompt-prefix-string) (lambda () "### "))
                        ((symbol-function 'macher-agent-send)
                         (lambda ()
                           (setq send-point (point))
                           (save-excursion
                             (goto-char (point-min))
                             (search-forward "<!-- macher-agent-gptel-bounds:")
                             (setq footer-pos-at-send (match-beginning 0))))))
                (expect (macher-agent-trigger-buffer chat-buf "midnight check" :auto-send t :defer-send nil)
                        :to-equal :prompt-sent)
                (let ((txt (with-current-buffer chat-buf (buffer-string))))
                  (expect txt :to-match "### midnight check\n")
                  (expect txt :not :to-match "### ### ")
                  (expect (string-match-p "### midnight check" txt)
                          :to-be-less-than
                          (string-match-p "<!-- macher-agent-gptel-bounds:" txt))
                  (expect (string-match-p "<!-- End: -->" txt)
                          :to-be-greater-than
                          (string-match-p "### midnight check" txt))
                  (expect send-point :to-be-less-than footer-pos-at-send))))
          (macher-agent-cancel-trigger 'a2a29-midnight)))))

  ;; --------------------------------------------------------------------------
  ;; A2A-30..A2A-33: TurnLifecycle.tla invariants
  ;; --------------------------------------------------------------------------
  (it "A2A-30: Root ERRS restores in-flight push back to pending-push and keeps Root parked until user consumes suffix"
    (macher-agent-test-with-git-workspace (_root _ctx root-buf)
      (let* ((u (macher-agent-unit-ensure root-buf))
             (item (list :label "cargo test" :kind :cli :result "PASS 5 tests")))
        (macher-agent-unit-set-lifecycle root-buf 'session)
        (macher-agent-unit-set-state root-buf 'running)
        (setf (macher-agent-unit-in-flight-push u) (list item))
        ;; Provider error while push was in flight restores push and keeps Root parked
        (macher-agent-unit-on-turn-end root-buf 'ERRS)
        (expect (macher-agent-unit-state-of root-buf) :to-equal 'parked)
        (expect (macher-agent-unit-in-flight-push u) :to-be nil)
        (expect (length (macher-agent-unit-pending-push u)) :to-equal 1)
        ;; User send consumes pending-push as wire-only prompt suffix
        (let ((suffix (macher-agent-unit-consume-push-suffix root-buf nil)))
          (expect suffix :to-match "cargo test")
          (expect suffix :to-match "PASS 5 tests")
          (expect (macher-agent-unit-pending-push u) :to-be nil)
          (expect (length (macher-agent-unit-in-flight-push u)) :to-equal 1)))))

  (it "A2A-31: guards submit_task_result while detached work or pending push exists, allows push-wake submit, and settles abandoned scopes cleanly"
    (macher-agent-test-with-git-workspace (_root parent-ctx parent-buf)
      (let* ((child-buf (macher-agent-add-subagent "*a2a-31-worker*" nil parent-buf nil parent-ctx))
             (child-ctx (with-current-buffer child-buf macher-agent-persistent-context))
             (detached-aborted nil)
             (parent-received nil))
        (unwind-protect
            (with-current-buffer child-buf
              (macher-agent-register-task-callback "a2a31-tid" (lambda (r) (setq parent-received r)))
              (macher-agent-push-routing "a2a31-tid" (buffer-name parent-buf) t)
              (macher-agent-unit-set-state child-buf 'running)
              ;; 1. Subagent requesting :replace-all without :submit does NOT halt at TRET
              (let ((info (list :buffer child-buf :tool-use '((:name "edit_context")))))
                (macher-agent-turn-request-stop child-buf :replace-all)
                (expect (macher-agent--tret-should-stop-p info) :to-be nil)
                (expect (memq :replace-all (macher-agent-unit-stop-reasons (macher-agent-unit-ensure child-buf)))
                        :to-be nil))
              ;; 2. Live detached CLI blocks premature submit_task_result without aborting the CLI
              (let* ((u (macher-agent-unit-ensure child-buf))
                     (root-scope (macher-agent-cancel-scope-ensure child-buf))
                     (cli-scope (macher-agent-cancel-scope-make-child root-scope)))
                (setf (macher-agent-cancel-scope-label cli-scope) "long-check")
                (macher-agent-cancel-scope-register cli-scope (lambda () (setq detached-aborted t)))
                (push cli-scope (macher-agent-unit-detached-clis u))
                (let ((reject-res (macher-agent-submit-task-result "Premature final answer" nil child-ctx)))
                  (expect reject-res :to-match "^ERROR: Cannot call submit_task_result while background operation")
                  (expect reject-res :to-match "long-check"))
                (expect detached-aborted :to-be nil)
                (expect (macher-agent-unit-detached-clis u) :not :to-be nil)
                (expect parent-received :to-be nil)
                ;; 3. Queued pending-push also blocks premature submit_task_result
                (setf (macher-agent-unit-detached-clis u) nil
                      (macher-agent-unit-pending-push u) (list (list :label "long-check" :kind :cli :result "OK")))
                (let ((reject-push (macher-agent-submit-task-result "Still premature" nil child-ctx)))
                  (expect reject-push :to-match "^ERROR: Cannot call submit_task_result while background operation"))
                (expect parent-received :to-be nil)
                ;; 4. Once moved to in-flight-push (active push-wake turn), submit_task_result succeeds!
                (setf (macher-agent-unit-in-flight-push u) (macher-agent-unit-pending-push u)
                      (macher-agent-unit-pending-push u) nil)
                (let ((ok-res (macher-agent-submit-task-result "Verified final answer" nil child-ctx)))
                  (expect ok-res :to-match "^SUCCESS: Result submitted"))
                (expect parent-received :not :to-be nil)
                ;; 5. Direct settle-fail / settle-done still atomically aborts any abandoned detached scopes
                (let* ((child2 (macher-agent-add-subagent "*a2a-31-worker2*" nil parent-buf nil parent-ctx))
                       (u2 (macher-agent-unit-ensure child2))
                       (r2 (macher-agent-cancel-scope-ensure child2))
                       (c2 (macher-agent-cancel-scope-make-child r2))
                       (c2-aborted nil))
                  (unwind-protect
                      (progn
                        (macher-agent-cancel-scope-register c2 (lambda () (setq c2-aborted t)))
                        (push c2 (macher-agent-unit-detached-clis u2))
                        (macher-agent-unit-settle-done child2)
                        (expect c2-aborted :to-be t)
                        (expect (macher-agent-unit-detached-clis u2) :to-be nil))
                    (when (buffer-live-p child2) (kill-buffer child2))))))
          (macher-agent-pop-task-callback "a2a31-tid")
          (when (buffer-live-p child-buf) (kill-buffer child-buf))))))

  (it "A2A-32: kill-buffer cascades disposal to owned descendants and notifies waiting parent with error"
    (macher-agent-test-with-git-workspace (_root root-ctx root-buf)
      (let* ((mid-buf (macher-agent-add-subagent "*a2a-32-mid*" nil root-buf nil root-ctx))
             (mid-ctx (with-current-buffer mid-buf macher-agent-persistent-context))
             (leaf-buf (macher-agent-add-subagent "*a2a-32-leaf*" nil mid-buf nil mid-ctx))
             (root-got-err nil))
        (unwind-protect
            (progn
              (macher-agent-register-task-callback "a2a32-mid-tid" (lambda (r) (setq root-got-err r)))
              (with-current-buffer mid-buf
                (macher-agent-push-routing "a2a32-mid-tid" (buffer-name root-buf) t)
                (macher-agent-unit-set-state mid-buf 'running))
              (puthash (buffer-name mid-buf) (list (buffer-name leaf-buf)) macher-agent-a2a-ownership)
              (with-current-buffer leaf-buf
                (macher-agent-unit-set-lifecycle leaf-buf 'parent-turn mid-buf)
                (macher-agent-unit-set-state leaf-buf 'running))
              ;; Kill mid-buf -> parent receives error and owned leaf is synchronously disposed + reaped
              (kill-buffer mid-buf)
              (expect (plist-get root-got-err :status) :to-equal 'error)
              (expect (plist-get root-got-err :error) :to-match "killed")
              (expect (or (not (buffer-live-p leaf-buf))
                          (macher-agent-unit-disposed-p leaf-buf))
                      :to-be t)
              (macher-agent-test-wait-until (lambda () (not (buffer-live-p leaf-buf))) 2.0)
              (expect (buffer-live-p leaf-buf) :to-be nil))
          (macher-agent-pop-task-callback "a2a32-mid-tid")
          (when (buffer-live-p mid-buf) (kill-buffer mid-buf))
          (when (buffer-live-p leaf-buf) (kill-buffer leaf-buf))))))

  (it "A2A-33: OwnerAcyclic rejects grandchild delegating back to an ancestor buffer"
    (macher-agent-test-with-git-workspace (_root root-ctx root-buf)
      (let* ((mid-buf (macher-agent-add-subagent "*a2a-33-mid*" nil root-buf nil root-ctx))
             (mid-ctx (with-current-buffer mid-buf macher-agent-persistent-context))
             (leaf-buf (macher-agent-add-subagent "*a2a-33-leaf*" nil mid-buf nil mid-ctx)))
        (unwind-protect
            (let* ((msg (macher-agent-make-a2a-payload
                         :transit-type :root-to-subagent
                         :type 'TASK_DELEGATION
                         :task-id "a2a33-cycle"
                         :target-buffer (buffer-name root-buf)
                         :metadata (list :buffer_name (buffer-name root-buf))))
                   (state (list :a2a-msg msg
                                :shared-state (list :parent-buffer leaf-buf)))
                   (res (macher-agent-a2a-pipe--validate-routing state))
                   (err (plist-get res :error-payload)))
              (expect err :not :to-be nil)
              (expect (plist-get err :error) :to-match "Circular routing detected"))
          (when (buffer-live-p leaf-buf) (kill-buffer leaf-buf))
          (when (buffer-live-p mid-buf) (kill-buffer mid-buf))))))

  (it "A2A-34: async callback captures triggering inline @skills and preserves them across push turns"
    (macher-agent-test-reset-env)
    (macher-agent-test-with-git-workspace (root ctx root-buf)
      (let* ((skill-dir (expand-file-name "skills/a2a34-inline" root))
             (_custom-tool (gptel-make-tool
                            :name "a2a34_special_tool"
                            :description "Inline skill tool"
                            :category "test"
                            :function (lambda () "ok")))
             (base-tool (gptel-make-tool
                         :name "a2a34_base_tool"
                         :description "Baseline tool"
                         :category "test"
                         :function (lambda () "base")))
             (handoff-res nil)
             (captured-finish nil))
        (make-directory skill-dir t)
        (with-temp-file (expand-file-name "SKILL.md" skill-dir)
          (insert "---\nname: a2a34-inline\ndescription: Inline async skill\nallowed-tools:\n  - a2a34_special_tool\n---\nINLINE_DIRECTIVE_A2A34\n"))
        (with-current-buffer root-buf
          (markdown-mode)
          (setq-local gptel-tools (list base-tool))
          (macher-agent-refresh-skills-and-tools ctx)
          ;; Turn 1: user prompt invokes inline @a2a34-inline and launches an async op
          (erase-buffer)
          (insert "### @a2a34-inline do async task")
          (let ((fsm1 (gptel-make-fsm :state 'INIT :info (list :buffer root-buf :position (point-max-marker)))))
            (with-temp-buffer
              (markdown-mode)
              (insert "### @a2a34-inline do async task")
              (setq-local gptel-tools (list base-tool))
              (macher-agent-sync-prompt-transformer #'ignore fsm1)
              (expect (plist-get (gptel-fsm-info fsm1) :inline-skills) :to-equal '(a2a34-inline))
              (expect (mapcar #'gptel-tool-name gptel-tools) :to-contain "a2a34_special_tool"))
            ;; Launch async op while fsm1 (with :inline-skills '(a2a34-inline)) is active
            (setq-local macher-agent-active-fsm fsm1)
            (macher-agent-unit-set-state root-buf 'running)
            (macher-agent-async-handoff
             :buffer root-buf
             :label "A2A34 bg"
             :kind :cli
             :timeout 0.04
             :handoff t
             :callback (lambda (r) (setq handoff-res r))
             :start-fn (lambda (fin) (setq captured-finish fin)))
            (macher-agent-test-wait-until (lambda () handoff-res) 2.0)
            (expect handoff-res :to-match "\\[ASYNC HANDOFF\\]"))
          (let ((u (macher-agent-unit-ensure root-buf)))
            ;; Turn 1 parks; intervening plain turn has NO inline skills (no cross-contamination!)
            (setq-local macher-agent-active-fsm nil)
            (macher-agent-unit-on-turn-end root-buf 'DONE)
            (expect (macher-agent-unit-state u) :to-equal 'parked)
            (let ((fsm-plain (gptel-make-fsm :state 'INIT :info (list :buffer root-buf :position (point-max-marker)))))
              (with-temp-buffer
                (markdown-mode)
                (insert "### quick unrelated plain turn")
                (setq-local gptel-tools (list base-tool))
                (macher-agent-sync-prompt-transformer #'ignore fsm-plain)
                (expect (plist-get (gptel-fsm-info fsm-plain) :inline-skills) :to-be nil)
                (expect (mapcar #'gptel-tool-name gptel-tools) :not :to-contain "a2a34_special_tool")))
            ;; Now original callback completes -> enqueues push item carrying :inline-skills '(a2a34-inline)!
            (cl-letf (((symbol-function 'macher-agent-unit--schedule-push-wake) #'ignore))
              (funcall captured-finish "BG_DONE"))
            (expect (length (macher-agent-unit-pending-push u)) :to-equal 1)
            (expect (plist-get (car (macher-agent-unit-pending-push u)) :inline-skills)
                    :to-equal '(a2a34-inline))
            ;; Move pending-push -> in-flight-push (as fire-push-wake does)
            (setf (macher-agent-unit-in-flight-push u) (macher-agent-unit-pending-push u)
                  (macher-agent-unit-pending-push u) nil)
            ;; Transient ERRS restores in-flight-push WITH its captured :inline-skills intact
            (macher-agent-unit-on-turn-end root-buf 'ERRS)
            (expect (macher-agent-unit-state u) :to-equal 'parked)
            (expect (plist-get (car (macher-agent-unit-pending-push u)) :inline-skills)
                    :to-equal '(a2a34-inline))
            ;; Push continuation turn restores a2a34-inline and its tools!
            (setf (macher-agent-unit-in-flight-push u) (macher-agent-unit-pending-push u)
                  (macher-agent-unit-pending-push u) nil)
            (let ((fsm2 (gptel-make-fsm :state 'INIT
                                        :info (list :buffer root-buf
                                                    :position (point-max-marker)
                                                    :macher-agent-wire-push-turn t))))
              (with-temp-buffer
                (markdown-mode)
                (insert "[SYSTEM ASYNC COMPLETION] BG_DONE")
                (setq-local gptel-tools (list base-tool))
                (macher-agent-sync-prompt-transformer #'ignore fsm2)
                (expect (plist-get (gptel-fsm-info fsm2) :inline-skills) :to-equal '(a2a34-inline))
                (expect (mapcar #'gptel-tool-name gptel-tools) :to-contain "a2a34_special_tool")
                (expect gptel-system-prompt :to-match "INLINE_DIRECTIVE_A2A34")))
            ;; Final settlement clears in-flight-push so next plain turn reverts cleanly to baseline
            (macher-agent-unit-on-turn-end root-buf 'DONE)
            (expect (macher-agent-unit-state u) :to-equal 'idle)
            (expect (macher-agent-unit-in-flight-inline-skills u) :to-be nil)
            (let ((fsm3 (gptel-make-fsm :state 'INIT :info (list :buffer root-buf :position (point-max-marker)))))
              (with-temp-buffer
                (markdown-mode)
                (insert "### plain follow-up without inline skill")
                (setq-local gptel-tools (list base-tool))
                (macher-agent-sync-prompt-transformer #'ignore fsm3)
                (expect (plist-get (gptel-fsm-info fsm3) :inline-skills) :to-be nil)
                (expect (mapcar #'gptel-tool-name gptel-tools) :not :to-contain "a2a34_special_tool"))))))))

  ;; --------------------------------------------------------------------------
  ;; A2A-35: Pending undelivered :batch push blocks spawning another batch
  ;; --------------------------------------------------------------------------
  (it "A2A-35: rejects a new delegate_tasks_to_subagents batch while a prior :batch completion is queued in pending-push"
    (macher-agent-test-with-git-workspace (_root ctx root-buf)
      (let* ((macher-agent-async-handoff-timeout 0.04)
             (dispatch-count 0)
             (saved-cb nil)
             (res1 nil)
             (res-while-active nil)
             (res-while-queued nil)
             (res-after-drain nil))
        (with-current-buffer root-buf
          (let ((u (macher-agent-unit-ensure root-buf))
                (fsm (gptel-make-fsm :state 'WAIT :info (list :buffer root-buf))))
            (setq-local macher-agent-active-fsm fsm)
            (macher-agent-unit-set-state root-buf 'running)
            (cl-letf (((symbol-function 'macher-agent-a2a-dispatch)
                       (lambda (_payloads cb _ctx)
                         (setq dispatch-count (1+ dispatch-count)
                               saved-cb cb)))
                      ((symbol-function 'macher-agent-unit--schedule-push-wake) #'ignore))
              ;; 1. Launch batch 1 and wait for async handoff
              (macher-agent-delegate-tasks
               (vector (list :buffer_name "*a2a35-w1*" :presets nil :instructions "step 1"))
               (lambda (r) (setq res1 r))
               ctx)
              (macher-agent-test-wait-until (lambda () res1) 2.0)
              (expect res1 :to-match "\\[ASYNC HANDOFF\\]")
              (expect dispatch-count :to-equal 1)
              (expect (macher-agent-unit-active-batch u) :not :to-be nil)
              ;; 2. Calling delegate again while active-batch is set is rejected
              (macher-agent-delegate-tasks
               (vector (list :buffer_name "*a2a35-w2*" :presets nil :instructions "step 2"))
               (lambda (r) (setq res-while-active r))
               ctx)
              (expect res-while-active :to-match "already executing")
              (expect dispatch-count :to-equal 1)
              ;; 3. Batch 1 completes BEFORE root turn ends -> active-batch clears,
              ;;    and result lands in pending-push with :kind :batch.
              (funcall saved-cb (list "BATCH_1_DONE"))
              (expect (macher-agent-unit-active-batch u) :to-be nil)
              (expect (length (macher-agent-unit-pending-push u)) :to-equal 1)
              (expect (plist-get (car (macher-agent-unit-pending-push u)) :kind) :to-equal :batch)
              ;; 4. Calling delegate before pending-push is delivered MUST be rejected
              (macher-agent-delegate-tasks
               (vector (list :buffer_name "*a2a35-w2*" :presets nil :instructions "step 2"))
               (lambda (r) (setq res-while-queued r))
               ctx)
              (expect res-while-queued :to-match "already finished and its result is queued")
              (expect dispatch-count :to-equal 1)
              (expect (macher-agent-unit-active-batch u) :to-be nil)
              ;; 5. Once pending-push is popped for delivery, a new batch is allowed
              (setf (macher-agent-unit-in-flight-push u) (macher-agent-unit-pending-push u)
                    (macher-agent-unit-pending-push u) nil)
              (macher-agent-delegate-tasks
               (vector (list :buffer_name "*a2a35-w2*" :presets nil :instructions "step 2"))
               (lambda (r) (setq res-after-drain r))
               ctx)
              (expect dispatch-count :to-equal 2)
              (funcall saved-cb (list "BATCH_2_DONE"))
              (expect res-after-drain :to-equal "BATCH_2_DONE")))))))

  ;; --------------------------------------------------------------------------
  ;; A2A-36: Fire-and-forget execute_subagents runs independently without push
  ;; --------------------------------------------------------------------------
  (it "A2A-36: execute_subagents launches fire-and-forget background sub-agents that survive parent DONE, settle on plain text, and do not push"
    (macher-agent-test-with-git-workspace (_root ctx root-buf)
      (let ((display-called nil)
            (launch-res nil)
            (merged-payloads nil)
            (captured-bg-buf nil)
            (captured-task-id nil)
            (macher-agent-display-subagent-fn (lambda (_b) (setq display-called t))))
        (unwind-protect
            (with-current-buffer root-buf
              (let ((u (macher-agent-unit-ensure root-buf))
                    (orig-merge (symbol-function 'macher-agent-run-pipeline)))
                (macher-agent-unit-set-state root-buf 'running)
                (cl-letf (((symbol-function 'gptel-send)
                           (lambda (&rest _)
                             (setq captured-bg-buf (current-buffer))))
                          ((symbol-function 'macher-agent-run-pipeline)
                           (lambda (stage payload)
                             (when (eq stage 'payload-merge)
                               (push payload merged-payloads))
                             (funcall orig-merge stage payload))))
                  ;; 1. Launch fire-and-forget background sub-agent
                  (macher-agent-execute-background-subagents
                   (vector (list :buffer_name "*a2a36-bg*"
                                 :instructions "Do independent background work."))
                   (lambda (r) (setq launch-res r))
                   ctx)
                  (expect launch-res :to-match "SUCCESS: Background sub-agent '\\*a2a36-bg\\*' dispatched\\.")
                  (expect display-called :to-be nil)
                  (expect (macher-agent-unit-active-batch u) :to-be nil)
                  (expect (macher-agent-unit-pending-push u) :to-be nil)
                  (expect (buffer-live-p captured-bg-buf) :to-be t)
                  (with-current-buffer captured-bg-buf
                    (expect macher-agent-routing-stack :to-be nil)
                    (expect macher-agent-current-task-id :to-be nil)
                    (expect (macher-agent-unit-state-of captured-bg-buf) :to-equal 'running))
                  ;; Capture its registered task-id so we can verify zero callback leak
                  (maphash (lambda (k _v) (setq captured-task-id k)) macher-agent-task-callbacks)
                  (expect captured-task-id :to-be-truthy)
                  ;; 2. Parent finishes normally -> goes idle (NOT parked), and running bg child survives!
                  (macher-agent-unit-on-turn-end root-buf 'DONE)
                  (expect (macher-agent-unit-state u) :to-equal 'idle)
                  (expect (buffer-live-p captured-bg-buf) :to-be t)
                  (expect (macher-agent-unit-state-of captured-bg-buf) :to-equal 'running)
                  ;; 3. Background child finishes in plain text (no submit_task_result needed)
                  (with-current-buffer captured-bg-buf
                    (goto-char (point-max))
                    (let ((rbeg (point)))
                      (insert "Background work finished cleanly.")
                      (run-hook-with-args 'gptel-post-response-functions rbeg (point)))
                    (macher-agent-unit-on-turn-end captured-bg-buf 'DONE))
                  ;; Callback popped, payload-merge ran with :child-context, no push queued on parent, bg disposed
                  (expect (gethash captured-task-id macher-agent-task-callbacks) :to-be nil)
                  (expect (length merged-payloads) :to-equal 1)
                  (expect (macher-agent-valid-context-p (plist-get (car merged-payloads) :child-context))
                          :to-be t)
                  (expect (macher-agent-unit-pending-push u) :to-be nil)
                  (expect (macher-agent-unit-state u) :to-equal 'idle)
                  (expect (macher-agent-unit-disposed-p captured-bg-buf) :to-be t))))
          (when (and captured-bg-buf (buffer-live-p captured-bg-buf))
            (kill-buffer captured-bg-buf))))))

  ;; --------------------------------------------------------------------------
  ;; A2A-37: Agent-facing schedule_oneshot_trigger (wire-push Option A)
  ;; --------------------------------------------------------------------------
  (it "A2A-37: schedule_oneshot_trigger delivers wire-only push wakes with guards, inline-skills preservation, and kill-buffer cleanup"
    (macher-agent-test-with-git-workspace (_root ctx root-buf)
      (let* ((macher-agent-oneshot-trigger-min-seconds 0.02)
             (macher-agent-oneshot-trigger-max-per-buffer 2)
             (tool (macher-agent-resolve-tool "schedule_oneshot_trigger" nil nil ctx))
             (sent-pushes nil)
             (orig-buf-text nil)
             (ephem-buf nil))
        (expect (macher-agent-tool-valid-p tool) :to-be t)
        (expect (gptel-tool-name tool) :to-equal "schedule_oneshot_trigger")
        (unwind-protect
            (with-current-buffer root-buf
              (let ((u (macher-agent-unit-ensure root-buf))
                    (bname (buffer-name root-buf)))
                (insert "### User prompt\n\nExisting reply.")
                (setq orig-buf-text (buffer-string))
                ;; 1. Guard checks: invalid time, too-short delay, empty comment
                (expect (macher-agent-schedule-oneshot-trigger "banana" "check CI" "t-bad" ctx)
                        :to-match "ERROR: Invalid time")
                (expect (macher-agent-schedule-oneshot-trigger "0.001" "check CI" "t-short" ctx)
                        :to-match "ERROR: Trigger delay must be at least")
                (expect (macher-agent-schedule-oneshot-trigger "5 sec" "   " "t-empty" ctx)
                        :to-match "ERROR: `comment' must be a non-empty string")
                ;; 2. Rejects ephemeral task/parent-turn sub-agents
                (setq ephem-buf (macher-agent-add-subagent "*a2a37-ephem*" nil root-buf nil ctx))
                (with-current-buffer ephem-buf
                  (expect (macher-agent-schedule-oneshot-trigger "5 sec" "hi" "e1")
                          :to-match "ERROR: Only persistent session buffers"))
                ;; 3. Schedule via tool while active FSM carries :inline-skills '(plan)
                (let* ((fsm (gptel-make-fsm :state 'TOOL
                                            :info (list :buffer root-buf
                                                        :inline-skills '(plan))))
                       (tool-out nil))
                  (setq-local macher-agent-active-fsm fsm)
                  (macher-agent-unit-set-state root-buf 'running)
                  (funcall (gptel-tool-function tool)
                           (lambda (r) (setq tool-out r))
                           "0.05" "Check CI build status" "ci-check")
                  (expect tool-out :to-match "SUCCESS: Scheduled one-shot trigger 'ci-check'"))
                ;; 4. Turn ends normally -> buffer settles to idle (NOT parked!)
                (setq-local macher-agent-active-fsm nil)
                (macher-agent-unit-on-turn-end root-buf 'DONE)
                (expect (macher-agent-unit-state u) :to-equal 'idle)
                ;; 5. Timer fires -> delivers wire-only push preserving inline-skills without mutating buffer
                (let ((macher-agent-send-push-turn-function
                       (lambda (buf prompt &rest _)
                         (push (list buf prompt (macher-agent-unit-in-flight-inline-skills u))
                               sent-pushes))))
                  (macher-agent-test-wait-until (lambda () sent-pushes) 3.0))
                (expect (length sent-pushes) :to-equal 1)
                (expect (nth 0 (car sent-pushes)) :to-be root-buf)
                (expect (nth 1 (car sent-pushes)) :to-match "\\[SYSTEM SCHEDULED TRIGGER\\]")
                (expect (nth 1 (car sent-pushes)) :to-match "\\[SCHEDULED TRIGGER: ci-check\\]")
                (expect (nth 1 (car sent-pushes)) :to-match "Check CI build status")
                (expect (nth 2 (car sent-pushes)) :to-equal '(plan))
                ;; User-facing buffer untouched!
                (expect (buffer-string) :to-equal orig-buf-text)
                ;; Settle push turn back to idle
                (macher-agent-unit-on-turn-end root-buf 'DONE)
                (expect (macher-agent-unit-state u) :to-equal 'idle)
                ;; 6. Per-buffer cap (max 2) ignores already-fired resident timer, allows overwrite by ID,
                ;;    and rejects a 3rd distinct active timer
                (expect (macher-agent-schedule-oneshot-trigger "60 sec" "rem 1" "r1" ctx)
                        :to-match "SUCCESS: Scheduled one-shot trigger 'r1'")
                (expect (macher-agent-schedule-oneshot-trigger "60 sec" "rem 2" "r2" ctx)
                        :to-match "SUCCESS: Scheduled one-shot trigger 'r2'")
                ;; Overwriting r1 succeeds even at cap
                (expect (macher-agent-schedule-oneshot-trigger "120 sec" "rem 1 updated" "r1" ctx)
                        :to-match "SUCCESS: Scheduled one-shot trigger 'r1'")
                ;; 3rd distinct active timer is rejected
                (expect (macher-agent-schedule-oneshot-trigger "60 sec" "rem 3" "r3" ctx)
                        :to-match "ERROR: Maximum of 2 active one-shot triggers")
                ;; 7. Cleanup timers explicitly and verify kill-buffer cancels pending timer
                (let ((kill-buf (generate-new-buffer "*a2a37-kill*")))
                  (with-current-buffer kill-buf
                    (macher-agent-unit-set-lifecycle kill-buf 'session)
                    (expect (macher-agent-schedule-oneshot-trigger "60 sec" "will cancel" "k1")
                            :to-match "SUCCESS: Scheduled one-shot trigger 'k1'")
                    (let ((kkey (list :timer (format "%s::k1" (buffer-name kill-buf)))))
                      (expect (gethash kkey macher-agent--triggers) :not :to-be nil)
                      (kill-buffer kill-buf)
                      (expect (gethash kkey macher-agent--triggers) :to-be nil))))
                (macher-agent-cancel-trigger (format "%s::ci-check" bname))
                (macher-agent-cancel-trigger (format "%s::r1" bname))
                (macher-agent-cancel-trigger (format "%s::r2" bname))))
          (when (and ephem-buf (buffer-live-p ephem-buf))
            (kill-buffer ephem-buf)))))))

(provide 'test-a2a)
;;; test-a2a.el ends here
