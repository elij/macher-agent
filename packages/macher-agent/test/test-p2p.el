;;; test-p2p.el --- Peer-to-peer messaging and wakeup synchronisation -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Specification 7: Peer-to-peer messaging and wakeup synchronisation
;; P2P-01..P2P-12

;;; Code:

(require 'cl-lib)
(require 'buttercup)
(require 'macher-agent-test-helpers)

(describe "7. Peer-to-peer messaging and wakeup synchronisation"

  (before-each
    (macher-agent-test-reset-env))

  ;; --------------------------------------------------------------------------
  ;; P2P-01
  ;; --------------------------------------------------------------------------
  (it "P2P-01: wait-before-send invokes wake callback without overwriting routing stack or ephemeral state"
    (macher-agent-test-with-git-workspace (_root orch-ctx orch-buf)
      (let* ((rec-buf (macher-agent-add-subagent "*p2p-01-receiver*" nil orch-buf nil orch-ctx))
             (rec-ctx (with-current-buffer rec-buf macher-agent-persistent-context))
             (sender-buf (macher-agent-add-subagent "*p2p-01-sender*" nil orch-buf nil orch-ctx))
             (sender-ctx (with-current-buffer sender-buf macher-agent-persistent-context))
             (orch-final-result nil)
             (task-id "orch-to-rec-task-01")
             (wake-received nil))

        (unwind-protect
            (progn
              ;; 1. Orchestrator delegates task to receiver
              (macher-agent-register-task-callback task-id (lambda (res) (setq orch-final-result res)))
              (with-current-buffer rec-buf
                (macher-agent-unit-set-lifecycle rec-buf 'task orch-buf)
                (macher-agent-push-routing task-id (buffer-name orch-buf) t))

              (let ((saved-stack (with-current-buffer rec-buf macher-agent-routing-stack)))
                ;; 2. Receiver calls wait-for-peer-message and suspends
                (with-current-buffer rec-buf
                  (macher-agent-wait-for-peer-message
                   (lambda (msg) (setq wake-received msg))
                   rec-ctx))

                ;; Verify wake callback is registered and unit is waiting-msg
                (expect (macher-agent-get-wake-callback (buffer-name rec-buf)) :not :to-be nil)
                (expect (macher-agent-unit-state-of rec-buf) :to-equal 'waiting-msg)

                ;; 3. Sender calls send-peer-message targeting receiver (non-recursive deferred wake)
                (with-current-buffer sender-buf
                  (macher-agent-send-peer-message (buffer-name rec-buf) "Hello Receiver from Sender" sender-ctx))

                ;; Must NOT run synchronously on sender stack; wakes on next timer tick
                (expect wake-received :to-be nil)
                (macher-agent-test-wait-until (lambda () wake-received) 2.0)
                (expect wake-received :to-match "Hello Receiver from Sender")

                ;; send-peer-message does NOT overwrite receiver's routing stack or task lifecycle
                (with-current-buffer rec-buf
                  (expect macher-agent-routing-stack :to-equal saved-stack)
                  (expect (macher-agent-unit-lifecycle-of rec-buf) :to-equal 'task)
                  ;; 4. Receiver calls submit_task_result
                  (macher-agent-submit-task-result "Receiver finished after wake" nil rec-ctx))

                ;; submit_task_result delivers final answer back to originating orchestrator
                (expect orch-final-result :not :to-be nil)
                (let ((payload (plist-get (macher-agent-transit-payload-payload orch-final-result) :payload)))
                  (expect payload :to-equal "Receiver finished after wake"))))
          (when (buffer-live-p rec-buf) (kill-buffer rec-buf))
          (when (buffer-live-p sender-buf) (kill-buffer sender-buf))))))

  ;; --------------------------------------------------------------------------
  ;; P2P-02
  ;; --------------------------------------------------------------------------
  (it "P2P-02: send-before-wait appends to FIFO message queue without reset, then wait pops and resolves immediately"
    (macher-agent-test-with-git-workspace (_root orch-ctx orch-buf)
      (let* ((rec-buf (macher-agent-add-subagent "*p2p-02-receiver*" nil orch-buf nil orch-ctx))
             (rec-ctx (with-current-buffer rec-buf macher-agent-persistent-context))
             (sender-buf (macher-agent-add-subagent "*p2p-02-sender*" nil orch-buf nil orch-ctx))
             (sender-ctx (with-current-buffer sender-buf macher-agent-persistent-context))
             (task-id "orch-to-rec-task-02")
             (orch-final-result nil)
             (resolved-msg nil)
             (gptel-send-called nil))

        (unwind-protect
            (progn
              ;; 1. Orchestrator delegates task to receiver
              (macher-agent-register-task-callback task-id (lambda (res) (setq orch-final-result res)))
              (with-current-buffer rec-buf
                (macher-agent-unit-set-lifecycle rec-buf 'task orch-buf)
                (macher-agent-push-routing task-id (buffer-name orch-buf) t))

              ;; 2. Before receiver calls wait-for-peer-message, sender dispatches message
              (cl-letf (((symbol-function 'gptel-send) (lambda () (setq gptel-send-called t))))
                (with-current-buffer sender-buf
                  (macher-agent-send-peer-message (buffer-name rec-buf) "Early message payload" sender-ctx)))

              ;; Message appended to receiver's FIFO message-queue without calling gptel-send
              (expect gptel-send-called :to-be nil)
              (with-current-buffer rec-buf
                (expect (length macher-agent-message-queue) :to-equal 1)
                (expect (car macher-agent-message-queue) :to-equal "Early message payload")

                ;; 3. Receiver calls wait-for-peer-message: pops queued message and resolves immediately
                (macher-agent-wait-for-peer-message
                 (lambda (msg) (setq resolved-msg msg))
                 rec-ctx)
                (expect resolved-msg :to-match "Early message payload")
                (expect macher-agent-message-queue :to-be nil)

                ;; Receiver calls submit_task_result
                (macher-agent-submit-task-result "Final answer after queued message" nil rec-ctx))

              (expect orch-final-result :not :to-be nil)
              (let ((payload (plist-get (macher-agent-transit-payload-payload orch-final-result) :payload)))
                (expect payload :to-equal "Final answer after queued message")))
          (when (buffer-live-p rec-buf) (kill-buffer rec-buf))
          (when (buffer-live-p sender-buf) (kill-buffer sender-buf))))))

  ;; --------------------------------------------------------------------------
  ;; P2P-03
  ;; --------------------------------------------------------------------------
  (it "P2P-03: handles multiple messages from different senders in strict FIFO order"
    (let* ((rec-buf (get-buffer-create "*p2p-03-receiver*"))
           (sender1-buf (get-buffer-create "*p2p-03-sender1*"))
           (sender2-buf (get-buffer-create "*p2p-03-sender2*"))
           (msg1-res nil)
           (msg2-res nil))
      (unwind-protect
          (progn
            ;; Sender 1 sends first message
            (with-current-buffer sender1-buf
              (macher-agent-send-peer-message (buffer-name rec-buf) "FIRST_MESSAGE"))
            ;; Sender 2 sends second message
            (with-current-buffer sender2-buf
              (macher-agent-send-peer-message (buffer-name rec-buf) "SECOND_MESSAGE"))

            (with-current-buffer rec-buf
              (expect (length macher-agent-message-queue) :to-equal 2)
              ;; First call pops FIRST_MESSAGE
              (macher-agent-wait-for-peer-message (lambda (res) (setq msg1-res res)))
              (expect msg1-res :to-match "FIRST_MESSAGE")
              (expect (length macher-agent-message-queue) :to-equal 1)

              ;; Second call pops SECOND_MESSAGE
              (macher-agent-wait-for-peer-message (lambda (res) (setq msg2-res res)))
              (expect msg2-res :to-match "SECOND_MESSAGE")
              (expect macher-agent-message-queue :to-be nil)))
        (when (buffer-live-p rec-buf) (kill-buffer rec-buf))
        (when (buffer-live-p sender1-buf) (kill-buffer sender1-buf))
        (when (buffer-live-p sender2-buf) (kill-buffer sender2-buf)))))

  ;; --------------------------------------------------------------------------
  ;; P2P-04
  ;; --------------------------------------------------------------------------
  (it "P2P-04: send_message resolves immediately upon dispatch without blocking on receiver"
    (let* ((rec-buf (get-buffer-create "*p2p-04-receiver*"))
           (sender-buf (get-buffer-create "*p2p-04-sender*"))
           (resolved-val nil))
      (unwind-protect
          (with-current-buffer sender-buf
            (setq resolved-val (macher-agent-send-peer-message (buffer-name rec-buf) "Non-blocking dispatch"))
            (expect resolved-val :to-match "SYSTEM: Message successfully dispatched"))
        (when (buffer-live-p rec-buf) (kill-buffer rec-buf))
        (when (buffer-live-p sender-buf) (kill-buffer sender-buf)))))

  ;; --------------------------------------------------------------------------
  ;; P2P-05
  ;; --------------------------------------------------------------------------
  (it "P2P-05: invokes macher-agent-peer-sync-hook with sender and receiver contexts on peer-to-peer dispatch"
    (macher-agent-test-with-git-workspace (_root orch-ctx orch-buf)
      (let* ((rec-buf (macher-agent-add-subagent "*p2p-05-receiver*" nil orch-buf nil orch-ctx))
             (sender-buf (macher-agent-add-subagent "*p2p-05-sender*" nil orch-buf nil orch-ctx))
             (sender-ctx (with-current-buffer sender-buf macher-agent-persistent-context))
             (rec-ctx (with-current-buffer rec-buf macher-agent-persistent-context))
             (synced-pair nil))
        (unwind-protect
            (let ((macher-agent-peer-sync-hook
                   (list (lambda (src tgt)
                           (setq synced-pair (list src tgt))))))
              ;; Send message from sender to receiver
              (with-current-buffer sender-buf
                (macher-agent-send-peer-message (buffer-name rec-buf) "Check shared file" sender-ctx))
              (expect synced-pair :to-equal (list sender-ctx rec-ctx)))
          (when (buffer-live-p rec-buf) (kill-buffer rec-buf))
          (when (buffer-live-p sender-buf) (kill-buffer sender-buf))))))

  ;; --------------------------------------------------------------------------
  ;; P2P-06
  ;; --------------------------------------------------------------------------
  (it "P2P-06: wait_for_message times out cleanly and restores running state when no peer message arrives"
    (macher-agent-test-with-git-workspace (_root orch-ctx orch-buf)
      (let* ((rec-buf (macher-agent-add-subagent "*p2p-06-timeout*" nil orch-buf nil orch-ctx))
             (rec-ctx (with-current-buffer rec-buf macher-agent-persistent-context))
             (macher-agent-wait-message-timeout 0.05)
             (wait-result nil))
        (unwind-protect
            (progn
              (with-current-buffer rec-buf
                (macher-agent-wait-for-peer-message
                 (lambda (msg) (setq wait-result msg))
                 rec-ctx))
              (expect (macher-agent-unit-state-of rec-buf) :to-equal 'waiting-msg)
              (macher-agent-test-wait-until (lambda () wait-result) 2.0)
              (expect wait-result :to-match "Timed out")
              (expect (macher-agent-unit-state-of rec-buf) :to-equal 'running)
              (expect (macher-agent-get-wake-callback (buffer-name rec-buf)) :to-be nil))
          (when (buffer-live-p rec-buf) (kill-buffer rec-buf))))))

  ;; --------------------------------------------------------------------------
  ;; P2P-07
  ;; --------------------------------------------------------------------------
  (it "P2P-07: wakes waiting batch sibling fast with deadlock error naming prematurely exited peer"
    (macher-agent-test-with-git-workspace (_root orch-ctx orch-buf)
      (let ((macher-agent-wait-message-timeout 30.0)
            (deleg-res nil)
            (verifier-wake nil))
        (unwind-protect
            (with-current-buffer orch-buf
              (cl-letf (((symbol-function 'gptel-send) (lambda () nil)))
                (macher-agent-delegate-tasks
                 (vector (list :buffer_name "*p2p-07-worker*" :instructions "Implement task")
                         (list :buffer_name "*p2p-07-verifier*" :instructions "Verify task"))
                 (lambda (res) (setq deleg-res res))
                 orch-ctx))
              (let ((worker-buf (get-buffer "*p2p-07-worker*"))
                    (verifier-buf (get-buffer "*p2p-07-verifier*")))
                (expect (buffer-live-p worker-buf) :to-be-truthy)
                (expect (buffer-live-p verifier-buf) :to-be-truthy)
                (let ((w-bref (macher-agent-unit-batch-ref (macher-agent-unit-ensure worker-buf)))
                      (v-bref (macher-agent-unit-batch-ref (macher-agent-unit-ensure verifier-buf))))
                  (expect w-bref :not :to-be nil)
                  (expect v-bref :to-be w-bref)

                  ;; Verifier waits for READY from worker
                  (with-current-buffer verifier-buf
                    (macher-agent-wait-for-peer-message
                     (lambda (msg) (setq verifier-wake msg))
                     (macher-agent-resolve-context verifier-buf)))
                  (expect (macher-agent-unit-state-of verifier-buf) :to-equal 'waiting-msg)

                  ;; Worker exits prematurely without sending READY
                  (macher-agent-unit-settle-fail worker-buf nil "Premature worker exit")
                  (expect (macher-agent-unit-batch-ref (macher-agent-unit-ensure worker-buf)) :to-be nil)

                  ;; Verifier wakes quickly via deadlock detector (far faster than 30s wait timeout)
                  (macher-agent-test-wait-until (lambda () verifier-wake) 2.0)
                  (expect verifier-wake :to-match
                          "^ERROR: Peer deadlock detected — no sibling is actively working (exited: \\*p2p-07-worker\\*)\\.")
                  (expect verifier-wake :to-match "submit_task_result")
                  (expect (macher-agent-unit-state-of verifier-buf) :to-equal 'running)
                  (expect (macher-agent-get-wake-callback (buffer-name verifier-buf)) :to-be nil)

                  ;; Verifier submits failure; batch completes and clears deadlock timer/batch-ref
                  (with-current-buffer verifier-buf
                    (macher-agent-submit-task-result
                     "FAILED: worker exited" nil (macher-agent-resolve-context verifier-buf)))
                  (macher-agent-test-wait-until (lambda () deleg-res) 2.0)
                  (expect (plist-get v-bref :deadlock-timer) :to-be nil)
                  (expect (plist-get v-bref :cleared) :to-be-truthy))))
          (when-let* ((b (get-buffer "*p2p-07-worker*"))) (kill-buffer b))
          (when-let* ((b (get-buffer "*p2p-07-verifier*"))) (kill-buffer b))))))

  ;; --------------------------------------------------------------------------
  ;; P2P-08
  ;; --------------------------------------------------------------------------
  (it "P2P-08: detects mutual wait_for_message deadlock between batch siblings and wakes both fast"
    (macher-agent-test-with-git-workspace (_root orch-ctx orch-buf)
      (let ((macher-agent-wait-message-timeout 30.0)
            (wake-a nil)
            (wake-b nil))
        (unwind-protect
            (with-current-buffer orch-buf
              (cl-letf (((symbol-function 'gptel-send) (lambda () nil)))
                (macher-agent-delegate-tasks
                 (vector (list :buffer_name "*p2p-08-peer-a*" :instructions "Peer A")
                         (list :buffer_name "*p2p-08-peer-b*" :instructions "Peer B"))
                 #'ignore
                 orch-ctx))
              (let ((buf-a (get-buffer "*p2p-08-peer-a*"))
                    (buf-b (get-buffer "*p2p-08-peer-b*")))
                ;; Peer A starts waiting while Peer B is still running -> NO false deadlock
                (with-current-buffer buf-a
                  (macher-agent-wait-for-peer-message
                   (lambda (msg) (setq wake-a msg))
                   (macher-agent-resolve-context buf-a)))
                (sleep-for 0.22)
                (expect wake-a :to-be nil)
                (expect (macher-agent-unit-state-of buf-a) :to-equal 'waiting-msg)

                ;; Peer B also enters wait_for_message with empty queue -> mutual deadlock!
                (with-current-buffer buf-b
                  (macher-agent-wait-for-peer-message
                   (lambda (msg) (setq wake-b msg))
                   (macher-agent-resolve-context buf-b)))

                ;; Both peers wake rapidly with mutual-wait deadlock error
                (macher-agent-test-wait-until (lambda () (and wake-a wake-b)) 2.0)
                (expect wake-a :to-match
                        "^ERROR: Peer deadlock detected — all remaining peers (\\*p2p-08-peer-a\\*, \\*p2p-08-peer-b\\*) are simultaneously waiting for a message with empty queues\\.")
                (expect wake-b :to-match
                        "^ERROR: Peer deadlock detected — all remaining peers (\\*p2p-08-peer-a\\*, \\*p2p-08-peer-b\\*) are simultaneously waiting for a message with empty queues\\.")
                (expect (macher-agent-unit-state-of buf-a) :to-equal 'running)
                (expect (macher-agent-unit-state-of buf-b) :to-equal 'running)
                (expect (macher-agent-get-wake-callback (buffer-name buf-a)) :to-be nil)
                (expect (macher-agent-get-wake-callback (buffer-name buf-b)) :to-be nil)))
          (when-let* ((b (get-buffer "*p2p-08-peer-a*"))) (kill-buffer b))
          (when-let* ((b (get-buffer "*p2p-08-peer-b*"))) (kill-buffer b))))))

  ;; --------------------------------------------------------------------------
  ;; P2P-09
  ;; --------------------------------------------------------------------------
  (it "P2P-09: extends wait_for_message past timeout while sibling is parked on detached-clis, then wakes on APPROVED"
    (macher-agent-test-with-git-workspace (_root orch-ctx orch-buf)
      (let ((macher-agent-wait-message-timeout 0.05)
            (worker-wake nil))
        (unwind-protect
            (with-current-buffer orch-buf
              (cl-letf (((symbol-function 'gptel-send) (lambda () nil)))
                (macher-agent-delegate-tasks
                 (vector (list :buffer_name "*p2p-09-worker*" :instructions "Wait for verification")
                         (list :buffer_name "*p2p-09-verifier*" :instructions "Run long TLC check"))
                 #'ignore
                 orch-ctx))
              (let* ((worker-buf (get-buffer "*p2p-09-worker*"))
                     (verifier-buf (get-buffer "*p2p-09-verifier*"))
                     (verifier-unit (macher-agent-unit-ensure verifier-buf))
                     (cli-scope (macher-agent-make-cancel-scope
                                 :buffer verifier-buf :label "tlc-check")))
                ;; Verifier parks while its detached CLI subprocess runs
                (setf (macher-agent-unit-detached-clis verifier-unit) (list cli-scope))
                (macher-agent-unit-set-state verifier-buf 'parked)
                (expect (macher-agent--unit-actively-working-p verifier-buf) :to-be-truthy)

                ;; Worker waits for APPROVED with a short 0.05s wait timeout
                (with-current-buffer worker-buf
                  (macher-agent-wait-for-peer-message
                   (lambda (msg) (setq worker-wake msg))
                   (macher-agent-resolve-context worker-buf)))
                (expect (macher-agent-unit-state-of worker-buf) :to-equal 'waiting-msg)

                ;; Sleep >4x wait-message-timeout and past 0.15s deadlock delay: must NOT time out!
                (sleep-for 0.22)
                (expect worker-wake :to-be nil)
                (expect (macher-agent-unit-state-of worker-buf) :to-equal 'waiting-msg)
                (expect (macher-agent-get-wake-callback (buffer-name worker-buf)) :not :to-be nil)

                ;; Detached CLI completes and verifier sends APPROVED
                (setf (macher-agent-unit-detached-clis verifier-unit) nil)
                (macher-agent-unit-set-state verifier-buf 'running)
                (with-current-buffer verifier-buf
                  (macher-agent-send-peer-message
                   (buffer-name worker-buf) "APPROVED"
                   (macher-agent-resolve-context verifier-buf)))

                ;; Worker wakes cleanly with APPROVED and cancels re-armed wait timer
                (macher-agent-test-wait-until (lambda () worker-wake) 2.0)
                (expect worker-wake :to-match "SYSTEM: Message received from \\*p2p-09-verifier\\*!")
                (expect worker-wake :to-match "APPROVED")
                (expect (macher-agent-unit-state-of worker-buf) :to-equal 'running)
                (expect (macher-agent-unit-wait-timer (macher-agent-unit-ensure worker-buf)) :to-be nil)))
          (when-let* ((b (get-buffer "*p2p-09-worker*"))) (kill-buffer b))
          (when-let* ((b (get-buffer "*p2p-09-verifier*"))) (kill-buffer b))))))

  ;; --------------------------------------------------------------------------
  ;; P2P-10
  ;; --------------------------------------------------------------------------
  (it "P2P-10: PlainTextStop uses P2P-aware recovery prompt for multi-sibling P2P batches without mandating immediate submit_task_result"
    (macher-agent-test-with-git-workspace (_root orch-ctx orch-buf)
      (let* ((send-tool (gptel-make-tool :name "send_message" :description "Send peer msg" :function #'ignore))
             (wait-tool (gptel-make-tool :name "wait_for_message" :description "Wait peer msg" :function #'ignore))
             (ptc-tool (gptel-make-tool :name "ptc_execution" :description "PTC gateway" :function #'ignore))
             (p2p-captured nil)
             (ptc-captured nil)
             (single-captured nil)
             (non-p2p-captured nil))
        (unwind-protect
            (progn
              ;; 1. Multi-sibling batch + direct gptel-tools P2P tools -> P2P-aware recovery prompt
              (with-current-buffer orch-buf
                (let ((w1-sends 0))
                  (cl-letf (((symbol-function 'gptel-send)
                             (lambda ()
                               (when (equal (buffer-name (current-buffer)) "*p2p-10-w1*")
                                 (setq w1-sends (1+ w1-sends))
                                 (if (= w1-sends 1)
                                     (progn
                                       (setq-local gptel-tools (list send-tool wait-tool))
                                       (let ((beg (point-max)))
                                         (goto-char beg)
                                         (insert "\nAssistant: Waiting before tool call.\n")
                                         (put-text-property beg (point-max) 'gptel 'response)
                                         (run-hook-with-args 'gptel-post-response-functions beg (point-max))))
                                   (setq p2p-captured (buffer-string)))))))
                    (macher-agent-delegate-tasks
                     (vector (list :buffer_name "*p2p-10-w1*" :instructions "Work 1")
                             (list :buffer_name "*p2p-10-w2*" :instructions "Work 2"))
                     #'ignore
                     orch-ctx))))
              (expect p2p-captured :not :to-be nil)
              (expect p2p-captured :to-match
                      "CRITICAL: Do not stop with plain text\\. Continue your delegated workflow using your tools (call send_message / wait_for_message when coordinating with peers, or submit_task_result only when your task is complete)\\.")
              (expect p2p-captured :not :to-match "Call `submit_task_result` now\\.")

              ;; 2. Multi-sibling batch + PTC-only mode (info :tools has only ptc_execution, P2P in :ptc-primitives)
              (with-temp-buffer
                (insert "Preliminary plain text.\n")
                (setq-local gptel-use-tools t)
                (setq-local gptel-tools (list ptc-tool))
                (setq-local macher-agent-current-task-id "task-p2p-10-ptc")
                (let* ((u (macher-agent-unit-ensure (current-buffer)))
                       (bref (list :children '("*p2p-10-ptc-1*" "*p2p-10-ptc-2*") :cancelled nil :cleared nil))
                       (fake-fsm (gptel-make-fsm
                                  :state 'DONE
                                  :info (list :buffer (current-buffer)
                                              :tools (list ptc-tool)
                                              :ptc-primitives '("send_message" "wait_for_message" "submit_task_result"))))
                       (hook-fn (macher-agent-make-transmit-response-hook #'ignore)))
                  (setf (macher-agent-unit-batch-ref u) bref)
                  (macher-agent-unit-set-state (current-buffer) 'running)
                  (setq-local macher-agent-active-fsm fake-fsm)
                  (cl-letf (((symbol-function 'gptel-send)
                             (lambda () (setq ptc-captured (buffer-string)))))
                    (funcall hook-fn (point-min) (point-max)))))
              (expect ptc-captured :not :to-be nil)
              (expect ptc-captured :to-match
                      "CRITICAL: Do not stop with plain text\\. Continue your delegated workflow using your tools (call send_message / wait_for_message when coordinating with peers, or submit_task_result only when your task is complete)\\.")
              (expect ptc-captured :not :to-match "Call `submit_task_result` now\\.")

              ;; 3. Single-worker batch with P2P tools -> still uses submit_task_result recovery prompt
              (with-temp-buffer
                (insert "Preliminary plain text.\n")
                (setq-local gptel-use-tools t)
                (setq-local gptel-tools (list send-tool wait-tool))
                (setq-local macher-agent-current-task-id "task-p2p-10-single")
                (let* ((u (macher-agent-unit-ensure (current-buffer)))
                       (bref (list :children '("*p2p-10-single*") :cancelled nil :cleared nil))
                       (hook-fn (macher-agent-make-transmit-response-hook #'ignore)))
                  (setf (macher-agent-unit-batch-ref u) bref)
                  (macher-agent-unit-set-state (current-buffer) 'running)
                  (cl-letf (((symbol-function 'gptel-send)
                             (lambda () (setq single-captured (buffer-string)))))
                    (funcall hook-fn (point-min) (point-max)))))
              (expect single-captured :to-match
                      "CRITICAL: You must submit your final answer using the `submit_task_result` tool\\. Do not reply with plain text\\. Call `submit_task_result` now\\.")

              ;; 4. Multi-sibling batch WITHOUT P2P tools -> still uses submit_task_result recovery prompt
              (with-temp-buffer
                (insert "Preliminary plain text.\n")
                (setq-local gptel-use-tools t)
                (setq-local gptel-tools nil)
                (setq-local macher-agent-current-task-id "task-p2p-10-non-p2p")
                (let* ((u (macher-agent-unit-ensure (current-buffer)))
                       (bref (list :children '("*p2p-10-a*" "*p2p-10-b*") :cancelled nil :cleared nil))
                       (hook-fn (macher-agent-make-transmit-response-hook #'ignore)))
                  (setf (macher-agent-unit-batch-ref u) bref)
                  (macher-agent-unit-set-state (current-buffer) 'running)
                  (cl-letf (((symbol-function 'gptel-send)
                             (lambda () (setq non-p2p-captured (buffer-string)))))
                    (funcall hook-fn (point-min) (point-max)))))
              (expect non-p2p-captured :to-match
                      "CRITICAL: You must submit your final answer using the `submit_task_result` tool\\. Do not reply with plain text\\. Call `submit_task_result` now\\."))
          (when-let* ((b (get-buffer "*p2p-10-w1*"))) (kill-buffer b))
          (when-let* ((b (get-buffer "*p2p-10-w2*"))) (kill-buffer b))))))

  ;; --------------------------------------------------------------------------
  ;; P2P-11
  ;; --------------------------------------------------------------------------
  (it "P2P-11: injects PEER ROSTER directive, auto-resolves unambiguous batch peer names, and lists live/exited siblings on mismatch"
    (macher-agent-test-with-git-workspace (_root orch-ctx orch-buf)
      (let ((send-tool (gptel-make-tool :name "send_message" :description "Send peer msg" :function #'ignore))
            (wait-tool (gptel-make-tool :name "wait_for_message" :description "Wait peer msg" :function #'ignore)))
        (unwind-protect
            (with-current-buffer orch-buf
              (cl-letf (((symbol-function 'gptel-send) (lambda () nil)))
                (macher-agent-delegate-tasks
                 (vector (list :buffer_name "*p2p-11-w1-w2*" :instructions "Work 1")
                         (list :buffer_name "*p2p-11-w2-w2*" :instructions "Work 2")
                         (list :buffer_name "*p2p-11-verifier-w2*" :instructions "Verify"))
                 #'ignore
                 orch-ctx))
              (let* ((w1-buf (get-buffer "*p2p-11-w1-w2*"))
                     (w2-buf (get-buffer "*p2p-11-w2-w2*"))
                     (v-buf (get-buffer "*p2p-11-verifier-w2*"))
                     (w1-ctx (buffer-local-value 'macher-agent-persistent-context w1-buf)))
                ;; 1. Transmission core-directives step injects exact PEER ROSTER for multi-sibling P2P batch
                (with-current-buffer w1-buf
                  (setq-local gptel-tools (list send-tool wait-tool))
                  (let* ((st (make-macher-agent-transmission-state
                              :target-buffer w1-buf
                              :tools (list send-tool wait-tool)))
                         (_ (macher-agent-pipe--init-core-directives st))
                         (dirs (string-join (macher-agent-transmission-state-directives st) "\n")))
                    (expect dirs :to-match "PEER ROSTER: Your buffer name is \"\\*p2p-11-w1-w2\\*\"\\.")
                    (expect dirs :to-match "\"\\*p2p-11-w2-w2\\*\"")
                    (expect dirs :to-match "\"\\*p2p-11-verifier-w2\\*\"")))

                ;; 2. Bare stem, wave-suffix, case-insensitive, and stray-quote names auto-resolve unambiguously
                (with-current-buffer w1-buf
                  (expect (macher-agent-send-peer-message "p2p-11-verifier-w2" "msg-bare-stem" w1-ctx)
                          :to-equal "SYSTEM: Message successfully dispatched to *p2p-11-verifier-w2*.")
                  (expect (macher-agent-send-peer-message "p2p-11-verifier" "msg-wave-suffix" w1-ctx)
                          :to-equal "SYSTEM: Message successfully dispatched to *p2p-11-verifier-w2*.")
                  (expect (macher-agent-send-peer-message "*p2p-11-verifier-w2*\"" "msg-stray-quote" w1-ctx)
                          :to-equal "SYSTEM: Message successfully dispatched to *p2p-11-verifier-w2*.")
                  (expect (macher-agent-send-peer-message "*P2P-11-W2-W2*" "msg-case" w1-ctx)
                          :to-equal "SYSTEM: Message successfully dispatched to *p2p-11-w2-w2*."))
                (expect (buffer-local-value 'macher-agent-message-queue v-buf)
                        :to-equal '("msg-bare-stem" "msg-wave-suffix" "msg-stray-quote"))
                (expect (buffer-local-value 'macher-agent-message-queue w2-buf)
                        :to-equal '("msg-case"))

                ;; 3. Unknown target inside batch lists live sibling buffer names
                (with-current-buffer w1-buf
                  (let ((err (macher-agent-send-peer-message "*nonexistent*" "hi" w1-ctx)))
                    (expect err :to-match "^ERROR: Buffer '\\*nonexistent\\*' does not exist\\. Live batch siblings:")
                    (expect err :to-match "\\*p2p-11-w2-w2\\*")
                    (expect err :to-match "\\*p2p-11-verifier-w2\\*")))

                ;; 4. When all siblings have exited, mismatch reports exited peers and directs submit_task_result
                (macher-agent-unit-settle-fail w2-buf nil "done")
                (macher-agent-unit-settle-fail v-buf nil "done")
                (with-current-buffer w1-buf
                  (let ((err (macher-agent-send-peer-message "*p2p-11-verifier-w2*" "late" w1-ctx)))
                    (expect err :to-match "^ERROR: Buffer '\\*p2p-11-verifier-w2\\*' does not exist\\. No live siblings remain")
                    (expect err :to-match "submit_task_result")))

                ;; 5. Standalone send outside a batch keeps exact legacy error message
                (with-current-buffer orch-buf
                  (expect (macher-agent-send-peer-message "*no-such-standalone*" "hi" orch-ctx)
                          :to-equal "ERROR: Buffer '*no-such-standalone*' does not exist."))))
          (when-let* ((b (get-buffer "*p2p-11-w1-w2*"))) (kill-buffer b))
          (when-let* ((b (get-buffer "*p2p-11-w2-w2*"))) (kill-buffer b))
          (when-let* ((b (get-buffer "*p2p-11-verifier-w2*"))) (kill-buffer b))))))

  ;; --------------------------------------------------------------------------
  ;; P2P-12
  ;; --------------------------------------------------------------------------
  (it "P2P-12: attributes sender on queued and live wakes and guards wait_for_message against caller's own pending async work"
    (macher-agent-test-with-git-workspace (_root orch-ctx orch-buf)
      (let* ((rec-buf (macher-agent-add-subagent "*p2p-12-receiver*" nil orch-buf nil orch-ctx))
             (rec-ctx (with-current-buffer rec-buf macher-agent-persistent-context))
             (sender-buf (macher-agent-add-subagent "*p2p-12-sender*" nil orch-buf nil orch-ctx))
             (sender-ctx (with-current-buffer sender-buf macher-agent-persistent-context))
             (rec-unit (macher-agent-unit-ensure rec-buf))
             (cli-scope (macher-agent-make-cancel-scope :buffer rec-buf :label "slow-check"))
             (queued-res nil)
             (blocked-res nil)
             (live-res nil))
        (unwind-protect
            (progn
              ;; 1. Queued send-before-wait keeps raw message-queue string and attributes sender on pop
              (with-current-buffer sender-buf
                (macher-agent-send-peer-message (buffer-name rec-buf) "QUEUED_MSG" sender-ctx))
              (expect (buffer-local-value 'macher-agent-message-queue rec-buf)
                      :to-equal '("QUEUED_MSG"))
              ;; Even while caller owns a detached CLI, non-empty inbox pops synchronously!
              (setf (macher-agent-unit-detached-clis rec-unit) (list cli-scope))
              (with-current-buffer rec-buf
                (macher-agent-wait-for-peer-message
                 (lambda (msg) (setq queued-res msg))
                 rec-ctx))
              (expect queued-res :to-match "SYSTEM: Message received from \\*p2p-12-sender\\*!")
              (expect queued-res :to-match "QUEUED_MSG")

              ;; 2. Empty inbox + live detached CLI rejects wait_for_message immediately without entering waiting-msg
              (with-current-buffer rec-buf
                (macher-agent-wait-for-peer-message
                 (lambda (msg) (setq blocked-res msg))
                 rec-ctx))
              (expect blocked-res :to-match "^ERROR: Cannot call wait_for_message while your own background operation")
              (expect blocked-res :to-match "slow-check")
              (expect (macher-agent-unit-state-of rec-buf) :not :to-equal 'waiting-msg)
              (expect (macher-agent-get-wake-callback (buffer-name rec-buf)) :to-be nil)

              ;; 3. Once detached CLI completes (even if in-flight-push is active), live wait succeeds & attributes sender!
              (setf (macher-agent-unit-detached-clis rec-unit) nil
                    (macher-agent-unit-in-flight-push rec-unit) (list (list :label "slow-check" :kind :cli :result "OK")))
              (with-current-buffer rec-buf
                (macher-agent-wait-for-peer-message
                 (lambda (msg) (setq live-res msg))
                 rec-ctx))
              (expect (macher-agent-unit-state-of rec-buf) :to-equal 'waiting-msg)
              (with-current-buffer sender-buf
                (macher-agent-send-peer-message (buffer-name rec-buf) "LIVE_MSG" sender-ctx))
              (macher-agent-test-wait-until (lambda () live-res) 2.0)
              (expect live-res :to-match "SYSTEM: Message received from \\*p2p-12-sender\\*!")
              (expect live-res :to-match "LIVE_MSG"))
          (when (buffer-live-p rec-buf) (kill-buffer rec-buf))
          (when (buffer-live-p sender-buf) (kill-buffer sender-buf)))))))

(provide 'test-p2p)
;;; test-p2p.el ends here
