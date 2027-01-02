;;; test-wire.el --- Shadow wire buffer and inter-turn KV cache invariants -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Specification 10: Shadow wire buffer, thoughtSignature preservation,
;; user-buffer edit reconciliation, and over-the-wire Turn 1 -> Turn 2 validation.
;; WIR-01, WIR-02, WIR-03, WIR-04, WIR-05, WIR-06

;;; Code:

(unless (featurep 'macher-agent-wire-test-setup)
  (load (expand-file-name "macher-agent-wire-test-setup.el"
                          (file-name-directory (or load-file-name buffer-file-name)))
        nil t))

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'buttercup)
(require 'macher-agent-test-helpers)
(require 'macher-agent-wire)
(require 'gptel-gemini)
(require 'gptel-anthropic)
(require 'gptel-openai)
(require 'gptel-openai-responses)
(require 'gptel-org)

(cl-defun macher-agent-test--simulate-gemini-tool-turn (buf backend &key
                                                            (steps 9)
                                                            (stream t)
                                                            (final-text "Completed architectural audit of macher-agent-core.el.")
                                                            (pre-tool-text nil)
                                                            (tool-call-fn nil))
  "Drive a realistic Gemini FSM turn on BUF with BACKEND across STEPS tool calls.
Simulates `INIT -> WAIT -> (TYPE -> TPRE -> TOOL -> TRET -> WAIT)* -> TYPE -> DONE'
using `gptel--parse-response' and `gptel--handle-tool-result' with `gptel-log-level'
bound to nil.  Optional TOOL-CALL-FN receives IDX and returns `(:name ... :args ...)'.
Returns a plist with `:step-snapshot', `:turn1-contents', and `:fsm'."
  (with-current-buffer buf
    (goto-char (point-max))
    (let* ((gptel-backend backend)
           (gptel-model 'gemini-3.1-pro-preview)
           (gptel-stream stream)
           (gptel-use-curl t)
           (gptel-log-level nil)
           (fsm (gptel-make-fsm :table (copy-alist gptel-send--transitions)
                                :handlers (copy-alist gptel-send--handlers)))
           (step-9-snapshot nil))
      (cl-letf (((symbol-function 'gptel-curl-get-response)
                 (lambda (f)
                   (let* ((inf (gptel-fsm-info f))
                          (st (plist-get inf :stream)))
                     (unless (plist-get inf :uuid)
                       (setf (gptel-fsm-info f)
                             (nconc (list :uuid "sim-uuid"
                                          :transformer
                                          (when (with-current-buffer (plist-get inf :buffer)
                                                  (and (derived-mode-p 'org-mode)
                                                       gptel-org-convert-response))
                                            (gptel--stream-convert-markdown->org
                                             (plist-get inf :position))))
                                    (unless (plist-get inf :callback)
                                      (list :callback (if st
                                                          #'gptel-curl--stream-insert-response
                                                        #'gptel--insert-response)))
                                    inf))))))
                ((symbol-function 'gptel--url-get-response) #'ignore))
        ;; Run INIT ->gptel-prompt-transform-functions -> gptel--realize-query -> WAIT
        (gptel-request nil
                       :stream stream
                       :transforms gptel-prompt-transform-functions
                       :fsm fsm)
        (expect (gptel-fsm-state fsm) :to-equal 'WAIT)
        ;; Drive STEPS tool iterations
        (dotimes (idx steps)
          (let* ((step-num (1+ idx))
                 (call-id (format "call_%d" (+ 3712240795627520620 step-num)))
                 (sig (format "Ev8ICvwIAWkUfRM7dMrKIKpjVhFOv0Amrg_STEP_%02d_%s=="
                              step-num (make-string 48 ?A)))
                 (thought-txt (format "**Inspecting Step %d**\n\nAnalysing directives and state slice %d...\n\n"
                                      step-num step-num))
                 (resp-payload
                  (list :candidates
                        (vector
                         (list :content
                               (list :role "model"
                                     :parts
                                     (vconcat
                                      (list (list :text thought-txt :thought t))
                                      (when (and (= idx 0) pre-tool-text)
                                        (list (list :text pre-tool-text)))
                                      (list (list :functionCall
                                                  (if tool-call-fn
                                                      (funcall tool-call-fn idx)
                                                    (list :name "wire_read_tool"
                                                          :args (list :path "macher-agent-core.el"
                                                                      :offset (* idx 60)
                                                                      :limit 60
                                                                      :show_line_numbers t)))
                                                  :id call-id
                                                  :thoughtSignature sig)
                                            (list :text ""))))
                               :finishReason "STOP"))))
                 (inf (gptel-fsm-info fsm))
                 (cb (plist-get inf :callback)))
            ;; WAIT -> TYPE
            (plist-put inf :http-status "200")
            (plist-put inf :status "HTTP/2 200")
            (gptel--fsm-transition fsm)
            (expect (gptel-fsm-state fsm) :to-equal 'TYPE)
            (let ((parsed-txt (gptel--parse-response
                               backend resp-payload inf (when stream 'include))))
              (when (plist-get inf :reasoning)
                (funcall cb (cons 'reasoning (plist-get inf :reasoning)) inf)
                (plist-put inf :reasoning nil)
                (when stream
                  (funcall cb '(reasoning . t) inf)
                  (plist-put inf :reasoning-block 'done)))
              (when (and parsed-txt (not (string-empty-p parsed-txt)))
                (funcall cb parsed-txt inf)))
            ;; Snapshot wire :data on the final intra-turn tool step
            ;; Execute TPRE -> TOOL -> TRET -> WAIT synchronously via tool function
            (gptel--fsm-transition fsm)
            (expect (gptel-fsm-state fsm) :to-equal 'WAIT)
            (when (= step-num steps)
              (setq step-9-snapshot
                    (macher-agent-wire-deep-copy-data
                     (plist-get (gptel-fsm-info fsm) :data))))))
        ;; Final response step: WAIT -> TYPE -> DONE
        (let* ((final-sig (concat "FinalSig_Ev8ICvwIAWkUfRM7dMrK_" (make-string 56 ?Z) "=="))
               (final-thought "**Synthesising Findings**\n\nAll slices verified; preparing concise summary.\n\n")
               (final-payload
                (list :candidates
                      (vector
                       (list :content
                             (list :role "model"
                                   :parts
                                   (vconcat
                                    (list (list :text final-thought :thought t))
                                    (if (and final-text (not (string-empty-p final-text)))
                                        (list (list :text final-text :thoughtSignature final-sig))
                                      (list (list :text "" :thoughtSignature final-sig)))))
                             :finishReason "STOP"))))
               (inf (gptel-fsm-info fsm))
               (cb (plist-get inf :callback)))
          (plist-put inf :http-status "200")
          (plist-put inf :status "HTTP/2 200")
          (gptel--fsm-transition fsm)
          (expect (gptel-fsm-state fsm) :to-equal 'TYPE)
          (let ((parsed-txt (gptel--parse-response
                             backend final-payload inf (when stream 'include))))
            (when (plist-get inf :reasoning)
              (funcall cb (cons 'reasoning (plist-get inf :reasoning)) inf)
              (plist-put inf :reasoning nil)
              (when stream
                (funcall cb '(reasoning . t) inf)
                (plist-put inf :reasoning-block 'done)))
            (when (and parsed-txt (not (string-empty-p parsed-txt)))
              (funcall cb parsed-txt inf))
            (when stream
              (funcall cb t inf)))
          ;; Capture complete Turn 1 :contents after macher-agent--capture-wire-done
          ;; and before gptel--fsm-last clears :data when gptel-log-level is nil
          (let ((complete-turn1-contents nil))
            (let* ((hs (copy-alist (gptel-fsm-handlers fsm)))
                   (done-hs (alist-get 'DONE hs))
                   (probe (lambda (f)
                            (setq complete-turn1-contents
                                  (macher-agent-wire-deep-copy-data
                                   (plist-get (plist-get (gptel-fsm-info f) :data) :contents))))))
              (setf (alist-get 'DONE hs)
                    (cl-mapcan (lambda (h)
                                 (if (eq h #'gptel--fsm-last)
                                     (list probe h)
                                   (list h)))
                               done-hs))
              (setf (gptel-fsm-handlers fsm) hs))
            (gptel--fsm-transition fsm)
            (expect (gptel-fsm-state fsm) :to-equal 'DONE)
            ;; Verify gptel--fsm-last actually cleared :contents on the finished FSM because gptel-log-level is nil
            (expect (plist-get (plist-get (gptel-fsm-info fsm) :data) :contents) :to-be nil)
            (list :step-snapshot step-9-snapshot
                  :turn1-contents complete-turn1-contents
                  :fsm fsm)))))))

(defun macher-agent-test--install-wire-ro-preset ()
  "Register local `wire_read_tool' and `wire-ro' preset without macher/VFS."
  (let ((rt (gptel-make-tool
             :name "wire_read_tool"
             :description "Read core slice"
             :category "perception"
             :include nil
             :args '((:name "path" :type "string")
                     (:name "offset" :type "integer" :optional t)
                     (:name "limit" :type "integer" :optional t)
                     (:name "show_line_numbers" :type "boolean" :optional t))
             :function (lambda (path &optional _offset _limit _show)
                         (if (file-exists-p path)
                             (with-temp-buffer (insert-file-contents path) (buffer-string))
                           "ok")))))
    (macher-agent-register-tool-in-gptel-tables rt "perception")
    (unless (local-variable-p 'gptel--known-presets)
      (setq-local gptel--known-presets (copy-alist (bound-and-true-p gptel--known-presets))))
    (setf (alist-get 'wire-ro gptel--known-presets)
          '(:system "You are a read-only code inspector." :tools ("wire_read_tool")))))

(describe "10. Shadow wire buffer and inter-turn KV cache invariants"

  (before-each
    (macher-agent-test-reset-env))

  ;; --------------------------------------------------------------------------
  ;; WIR-01
  ;; --------------------------------------------------------------------------
  (it "WIR-01: preserves Gemini thoughtSignature, thought:true, tool IDs, and KV prefix across turns in streaming and non-streaming modes"
    (macher-agent-test-with-git-workspace (_root ctx owner-buf
                                                 `(("macher-agent-core.el" . ,(make-string 4800 ?x))))
      (let* ((gptel--known-backends nil)
             (orig-presets (copy-alist (default-value 'gptel--known-presets)))
             (orig-tools (copy-tree (default-value 'gptel--known-tools)))
             (gemini-stream (gptel-make-gemini "WireGeminiStream"
                              :models '(gemini-3.1-pro-preview)
                              :stream t))
             (gemini-batch (gptel-make-gemini "WireGeminiBatch"
                             :models '(gemini-3.1-pro-preview)
                             :stream nil)))
        (unwind-protect
            (progn
              (dolist (mode-spec `((,gemini-stream t) (,gemini-batch nil)))
                (pcase-let ((`(,backend ,stream-flag) mode-spec))
                  (let ((chat-buf (generate-new-buffer
                                   (if stream-flag "*wir01-stream*" "*wir01-batch*"))))
                    (with-current-buffer chat-buf
                      (setq-local default-directory (macher-agent-context-project-root ctx))
                      (markdown-mode)
                      (gptel-mode 1)
                      (macher-agent-mode 1)
                      (setq-local gptel-backend backend)
                      (setq-local gptel-model 'gemini-3.1-pro-preview)
                      (setq-local gptel-stream stream-flag)
                      (macher-agent-initialize-skills ctx)
                      (macher-agent-test--install-wire-ro-preset)
                      (insert "### @wire-ro inspect core directives\n\n")
                      (let* ((res (macher-agent-test--simulate-gemini-tool-turn
                                   chat-buf backend :steps 9 :stream stream-flag))
                             (turn1-contents (plist-get res :turn1-contents)))
                        ;; Turn 1 produced 1 user + 18 tool-loop + 1 final = 20 entries
                        (expect (length turn1-contents) :to-equal 20)

                        ;; Turn 2 user prompt in chat-buf
                        (goto-char (point-max))
                        (insert "@wire-ro summarise session state\n\n")
                        (goto-char (point-max))

                        ;; Inspect Turn 2 wire payload via dry-run AND real INIT->WAIT
                        (let* ((dry-fsm (gptel-request nil
                                          :dry-run t
                                          :stream stream-flag
                                          :transforms gptel-prompt-transform-functions))
                               (dry-contents (plist-get (plist-get (gptel-fsm-info dry-fsm) :data)
                                                        :contents)))
                          (expect (length dry-contents) :to-equal 21)
                          ;; First 20 entries on Turn 2 MUST be byte-for-byte identical to Turn 1
                          (expect (seq-subseq dry-contents 0 20) :to-equal turn1-contents)
                          ;; Turn 1 user message must NOT contain "@wire-ro"
                          (expect (plist-get (aref (plist-get (aref dry-contents 0) :parts) 0) :text)
                                  :to-equal "inspect core directives")
                          ;; All intra-turn tool signatures/thoughts preserved (10 with streaming final, 9 in batch)
                          (let ((sig-count 0)
                                (thought-count 0)
                                (downgraded-thoughts 0)
                                (expected-count (if stream-flag 10 9)))
                            (dotimes (i 20)
                              (let ((parts (plist-get (aref dry-contents i) :parts)))
                                (cl-loop for p across parts do
                                         (when (plist-get p :thoughtSignature)
                                           (cl-incf sig-count))
                                         (when (plist-get p :thought)
                                           (cl-incf thought-count))
                                         (when (and (stringp (plist-get p :text))
                                                    (string-match-p "\\*\\*\\(Inspecting\\|Synthesising\\)"
                                                                    (plist-get p :text))
                                                    (not (plist-get p :thought)))
                                           (cl-incf downgraded-thoughts)))))
                            (expect sig-count :to-equal expected-count)
                            (expect thought-count :to-equal expected-count)
                            (expect downgraded-thoughts :to-equal 0)))))))))
          (set-default 'gptel--known-presets orig-presets)
          (set-default 'gptel--known-tools orig-tools)))))

  ;; --------------------------------------------------------------------------
  ;; WIR-02
  ;; --------------------------------------------------------------------------
  (it "WIR-02: keeps user chat buffer clean of thinking and tool blocks while maintaining fundamental-mode shadow buffer and cleanup"
    (macher-agent-test-with-git-workspace (_root ctx owner-buf
                                                 `(("macher-agent-core.el" . ,(make-string 6000 ?y))))
      (let* ((gptel--known-backends nil)
             (orig-presets (copy-alist (default-value 'gptel--known-presets)))
             (orig-tools (copy-tree (default-value 'gptel--known-tools)))
             (gemini (gptel-make-gemini "WireGemini02" :models '(gemini-3.1-pro-preview) :stream t)))
        (unwind-protect
            (progn
              (let ((chat-buf (generate-new-buffer "*wir02-clean*")))
                (with-current-buffer chat-buf
                  (setq-local default-directory (macher-agent-context-project-root ctx))
                  (markdown-mode)
                  (gptel-mode 1)
                  (macher-agent-mode 1)
                  ;; Fresh `macher-agent-mode' buffer leaves `gptel' display defaults untouched
                  (expect (local-variable-p 'gptel-include-reasoning) :to-be nil)
                  (expect (local-variable-p 'gptel-include-tool-results) :to-be nil)
                  (setq-local gptel-backend gemini)
                  (setq-local gptel-model 'gemini-3.1-pro-preview)
                  (setq-local gptel-include-reasoning nil)
                  (setq-local gptel-include-tool-results nil)
                  (macher-agent-initialize-skills ctx)
                  (macher-agent-test--install-wire-ro-preset)
                  (insert "### @wire-ro inspect core\n\n")
                  ;; Even when `gptel-include-reasoning' is nil in the user buffer,
                  ;; `macher-agent-sync-prompt-transformer' requests thoughts on the wire
                  ;; while keeping the user buffer's local setting nil
                  (let* ((probe-fsm (gptel-request nil
                                      :dry-run t
                                      :stream t
                                      :transforms gptel-prompt-transform-functions))
                         (probe-info (gptel-fsm-info probe-fsm))
                         (probe-gen (plist-get (plist-get probe-info :data) :generationConfig)))
                    (expect (plist-get probe-info :include-reasoning) :to-be t)
                    (expect (plist-get (plist-get probe-gen :thinkingConfig) :includeThoughts) :to-be t)
                    (expect (buffer-local-value 'gptel-include-reasoning chat-buf) :to-be nil))
                  (macher-agent-test--simulate-gemini-tool-turn
                   chat-buf gemini :steps 4 :stream t
                   :final-text "Short visible summary.")
                  (let ((wbuf (macher-agent-wire-buffer-for chat-buf nil))
                        (user-text (buffer-string)))
                    (expect (buffer-live-p wbuf) :to-be t)
                    (expect (string-prefix-p " *macher-agent-wire:" (buffer-name wbuf)) :to-be t)
                    ;; Shadow buffer performance invariants
                    (with-current-buffer wbuf
                      (expect major-mode :to-equal 'fundamental-mode)
                      (expect buffer-undo-list :to-be t)
                      (expect font-lock-mode :to-be nil)
                      (expect jit-lock-mode :to-be nil)
                      (expect bidi-display-reordering :to-be nil)
                      ;; Shadow buffer holds verbose thinking and tool outputs
                      (expect (buffer-string) :to-match "``` reasoning")
                      (expect (buffer-string) :to-match "Inspecting Step 1")
                      (expect (buffer-string) :to-match "``` tool")
                      (expect (buffer-string) :to-match "wire_read_tool"))
                    ;; User buffer stays clean and tiny
                    (expect user-text :to-match "Short visible summary\\.")
                    (expect user-text :not :to-match "Inspecting Step 1")
                    (expect user-text :not :to-match "``` reasoning")
                    (expect user-text :not :to-match "``` tool")
                    (expect (< (length user-text) 200) :to-be t)
                    (expect (> (with-current-buffer wbuf (buffer-size)) 2000) :to-be t))
                  ;; Killing chat-buf kills its shadow wire buffer automatically
                  (let ((wbuf (macher-agent-wire-buffer-for chat-buf nil)))
                    (kill-buffer chat-buf)
                    (expect (buffer-live-p wbuf) :to-be nil))))
              ;; Verify boolean `macher-agent-wire-buffer-mode' = t delegates user-buffer display
              ;; directly to `gptel-include-tool-results' (`call', `auto', `t') and
              ;; `gptel-include-reasoning' while replaying full wire entries across turns
              (let* ((macher-agent-wire-buffer-mode t)
                     (inc-tool (gptel-make-tool
                                :name "wir_included_probe"
                                :description "Included probe tool returning large output"
                                :function (lambda () (make-string 6000 ?z))
                                :include t
                                :category "test"))
                     (mix-call-fn
                      (lambda (idx)
                        (if (= idx 0)
                            (list :name "wire_read_tool"
                                  :args (list :path "macher-agent-core.el"
                                              :offset 1 :limit 60 :show_line_numbers t))
                          (list :name "wir_included_probe" :args nil)))))
                (setf (alist-get "wir_included_probe"
                                 (alist-get "test" gptel--known-tools nil nil #'equal)
                                 nil nil #'equal)
                      inc-tool)
                (puthash "wir_included_probe" inc-tool
                         (macher-agent-workspace-tools-registry ctx))
                ;; 1. `call': renders tool call headers + placeholder for all tools without full bodies
                ;; or reasoning, while Turn 2 replays full 6000-char wire results and thoughtSignatures
                (let ((call-buf (generate-new-buffer "*wir02-call*")))
                  (unwind-protect
                      (with-current-buffer call-buf
                        (setq-local default-directory (macher-agent-context-project-root ctx))
                        (markdown-mode)
                        (gptel-mode 1)
                        (macher-agent-mode 1)
                        (setq-local gptel-backend gemini)
                        (setq-local gptel-model 'gemini-3.1-pro-preview)
                        (setq-local gptel-include-reasoning nil)
                        (setq-local gptel-include-tool-results 'call)
                        (macher-agent-initialize-skills ctx)
                        (macher-agent-test--install-wire-ro-preset)
                        (setf (alist-get 'wir-compact-mix gptel--known-presets)
                              '(:system "Compact mix skill"
                                :tools ("wire_read_tool" "wir_included_probe")))
                        (insert "### @wir-compact-mix call mode check\n\n")
                        (let* ((res-c (macher-agent-test--simulate-gemini-tool-turn
                                       call-buf gemini :steps 2 :stream t
                                       :final-text "Call mode summary."
                                       :tool-call-fn mix-call-fn))
                               (t1-c (plist-get res-c :turn1-contents))
                               (u-txt (buffer-string)))
                          (expect u-txt :to-match "``` tool (wire_read_tool")
                          (expect u-txt :to-match "``` tool (wir_included_probe")
                          (expect u-txt :to-match
                                  "(Cached tool result — available during original generation but not replayed)")
                          (expect u-txt :not :to-match "Inspecting Step 1")
                          (expect u-txt :not :to-match "yyyyyyyyyyyy")
                          (expect u-txt :not :to-match "zzzzzzzzzzzz")
                          ;; Turn 2 replays full 6000-char tool results and thoughtSignatures for both tools
                          (goto-char (point-max))
                          (insert "follow-up in call mode\n\n")
                          (goto-char (point-max))
                          (let* ((fsm-c2 (gptel-request nil :dry-run t :stream t
                                                        :transforms gptel-prompt-transform-functions))
                                 (c-c2 (plist-get (plist-get (gptel-fsm-info fsm-c2) :data) :contents))
                                 (wire-json (gptel--json-encode c-c2)))
                            (expect (seq-subseq c-c2 0 (length t1-c)) :to-equal t1-c)
                            (expect wire-json :to-match "yyyyyyyyyyyy")
                            (expect wire-json :to-match "zzzzzzzzzzzz"))))
                    (when (buffer-live-p call-buf) (kill-buffer call-buf))))
                ;; 2. `auto': respects per-tool `:include' rules (`wire_read_tool' omitted,
                ;; `wir_included_probe' shown) while replaying full wire results for both
                (let ((auto-buf (generate-new-buffer "*wir02-auto*")))
                  (unwind-protect
                      (with-current-buffer auto-buf
                        (setq-local default-directory (macher-agent-context-project-root ctx))
                        (markdown-mode)
                        (gptel-mode 1)
                        (macher-agent-mode 1)
                        (setq-local gptel-backend gemini)
                        (setq-local gptel-model 'gemini-3.1-pro-preview)
                        (setq-local gptel-include-reasoning nil)
                        (setq-local gptel-include-tool-results 'auto)
                        (macher-agent-initialize-skills ctx)
                        (macher-agent-test--install-wire-ro-preset)
                        (setf (alist-get 'wir-compact-mix gptel--known-presets)
                              '(:system "Compact mix skill"
                                :tools ("wire_read_tool" "wir_included_probe")))
                        (insert "### @wir-compact-mix auto mode check\n\n")
                        (let* ((res-a (macher-agent-test--simulate-gemini-tool-turn
                                       auto-buf gemini :steps 2 :stream t
                                       :final-text "Auto mode summary."
                                       :tool-call-fn mix-call-fn))
                               (t1-a (plist-get res-a :turn1-contents))
                               (u-txt (buffer-string)))
                          (expect u-txt :not :to-match "wire_read_tool")
                          (expect u-txt :to-match "``` tool (wir_included_probe")
                          (expect u-txt :to-match "zzzzzzzzzzzz")
                          (expect u-txt :not :to-match "yyyyyyyyyyyy")
                          (expect u-txt :not :to-match "Inspecting Step 1")
                          (goto-char (point-max))
                          (insert "follow-up in auto mode\n\n")
                          (goto-char (point-max))
                          (let* ((fsm-a2 (gptel-request nil :dry-run t :stream t
                                                        :transforms gptel-prompt-transform-functions))
                                 (c-a2 (plist-get (plist-get (gptel-fsm-info fsm-a2) :data) :contents))
                                 (wire-json (gptel--json-encode c-a2)))
                            (expect (seq-subseq c-a2 0 (length t1-a)) :to-equal t1-a)
                            (expect wire-json :to-match "yyyyyyyyyyyy")
                            (expect wire-json :to-match "zzzzzzzzzzzz"))))
                    (when (buffer-live-p auto-buf) (kill-buffer auto-buf))))
                ;; 3. Mirror (`gptel-include-tool-results' = t and `gptel-include-reasoning' = t):
                ;; renders full reasoning and all tool outputs while replaying exact wire entries
                (let ((full-buf (generate-new-buffer "*wir02-mirror*")))
                  (unwind-protect
                      (with-current-buffer full-buf
                        (setq-local default-directory (macher-agent-context-project-root ctx))
                        (markdown-mode)
                        (gptel-mode 1)
                        (macher-agent-mode 1)
                        (setq-local gptel-backend gemini)
                        (setq-local gptel-model 'gemini-3.1-pro-preview)
                        (setq-local gptel-include-reasoning t)
                        (setq-local gptel-include-tool-results t)
                        (macher-agent-initialize-skills ctx)
                        (macher-agent-test--install-wire-ro-preset)
                        (setf (alist-get 'wir-compact-mix gptel--known-presets)
                              '(:system "Compact mix skill"
                                :tools ("wire_read_tool" "wir_included_probe")))
                        (insert "### @wir-compact-mix mirror full check\n\n")
                        (macher-agent-test--simulate-gemini-tool-turn
                         full-buf gemini :steps 2 :stream t
                         :final-text "Mirror full summary."
                         :tool-call-fn mix-call-fn)
                        (let ((u-txt (buffer-string)))
                          (expect u-txt :to-match "``` reasoning")
                          (expect u-txt :to-match "Inspecting Step 1")
                          (expect u-txt :to-match "yyyyyyyyyyyy")
                          (expect u-txt :to-match "zzzzzzzzzzzz")))
                    (when (buffer-live-p full-buf) (kill-buffer full-buf))))
                ;; 4. Upstream `gptel' default (`gptel-include-reasoning' = 'ignore):
                ;; displays folded reasoning block marked `'gptel 'ignore' in user buffer
                ;; while preserving raw `thought: true' and `thoughtSignature' on Turn 2 wire
                (let ((ign-buf (generate-new-buffer "*wir02-ignore*")))
                  (unwind-protect
                      (with-current-buffer ign-buf
                        (setq-local default-directory (macher-agent-context-project-root ctx))
                        (markdown-mode)
                        (gptel-mode 1)
                        (macher-agent-mode 1)
                        (setq-local gptel-backend gemini)
                        (setq-local gptel-model 'gemini-3.1-pro-preview)
                        (setq-local gptel-include-reasoning 'ignore)
                        (setq-local gptel-include-tool-results nil)
                        (macher-agent-initialize-skills ctx)
                        (macher-agent-test--install-wire-ro-preset)
                        (insert "### @wire-ro inspect with ignore reasoning\n\n")
                        (let* ((res-i (macher-agent-test--simulate-gemini-tool-turn
                                       ign-buf gemini :steps 1 :stream t
                                       :final-text "Ignore reasoning summary."))
                               (t1-i (plist-get res-i :turn1-contents))
                               (u-txt (buffer-string)))
                          (expect u-txt :to-match "``` reasoning")
                          (expect u-txt :to-match "Inspecting Step 1")
                          (goto-char (point-max))
                          (insert "follow-up after ignore reasoning\n\n")
                          (goto-char (point-max))
                          (let* ((fsm-i2 (gptel-request nil :dry-run t :stream t
                                                        :transforms gptel-prompt-transform-functions))
                                 (c-i2 (plist-get (plist-get (gptel-fsm-info fsm-i2) :data) :contents)))
                            (expect (seq-subseq c-i2 0 (length t1-i)) :to-equal t1-i))))
                    (when (buffer-live-p ign-buf) (kill-buffer ign-buf))))))
          (set-default 'gptel--known-presets orig-presets)
          (set-default 'gptel--known-tools orig-tools)))))

  ;; --------------------------------------------------------------------------
  ;; WIR-03
  ;; --------------------------------------------------------------------------
  (it "WIR-03: preserves raw Markdown wire entries and thoughtSignature in org-mode buffers with gptel-org-convert-response and cosmetic edits"
    (macher-agent-test-with-git-workspace (_root ctx _owner-buf
                                                 '(("macher-agent-core.el" . "(defun core () t)\n")))
      (let* ((gptel--known-backends nil)
             (orig-presets (copy-alist (default-value 'gptel--known-presets)))
             (orig-tools (copy-tree (default-value 'gptel--known-tools)))
             (gemini (gptel-make-gemini "WireGeminiOrg" :models '(gemini-3.1-pro-preview) :stream t))
             (org-buf (generate-new-buffer "*wir03-org*")))
        (unwind-protect
            (progn
              (with-current-buffer org-buf
                (setq-local default-directory (macher-agent-context-project-root ctx))
                (org-mode)
                (setq-local gptel-org-convert-response t)
                (gptel-mode 1)
                (macher-agent-mode 1)
                (setq-local gptel-backend gemini)
                (setq-local gptel-model 'gemini-3.1-pro-preview)
                (macher-agent-initialize-skills ctx)
                (macher-agent-test--install-wire-ro-preset)
                (insert "*** @wire-ro inspect core in org\n\n")
                (let* ((md-reply "Here is **bold** Markdown and `inline-code` across a long sentence that can be wrapped cleanly by fill-paragraph without altering words.")
                       (res (macher-agent-test--simulate-gemini-tool-turn
                             org-buf gemini :steps 2 :stream t :final-text md-reply))
                       (turn1-contents (plist-get res :turn1-contents)))
                  ;; Visible Org buffer converted **bold** -> *bold*
                  (expect (buffer-string) :to-match "\\*bold\\*")
                  ;; Apply cosmetic line-wrapping edit in the Org response region
                  (save-excursion
                    (goto-char (point-min))
                    (when (search-forward "*bold*" nil t)
                      (fill-paragraph)))
                  ;; Send Turn 2
                  (goto-char (point-max))
                  (insert "follow-up question in org\n\n")
                  (goto-char (point-max))
                  (let* ((fsm2 (gptel-request nil
                                 :dry-run t
                                 :stream t
                                 :transforms gptel-prompt-transform-functions))
                         (contents2 (plist-get (plist-get (gptel-fsm-info fsm2) :data) :contents)))
                    ;; Exact raw Markdown + thoughtSignature replayed despite Org conversion and fill-paragraph!
                    (expect (seq-subseq contents2 0 (length turn1-contents))
                            :to-equal turn1-contents)))

                ;; Also verify non-streaming mode (where macher-agent--ensure-final-wire-entry
                ;; constructs the final wire entry) preserves raw Markdown instead of Org text
                (erase-buffer)
                (macher-agent-wire-clear-buffer org-buf)
                (let ((gemini-batch (gptel-make-gemini "WireGeminiOrgBatch"
                                      :models '(gemini-3.1-pro-preview)
                                      :stream nil)))
                  (setq-local gptel-backend gemini-batch)
                  (setq-local gptel-stream nil)
                  (insert "*** @wire-ro batch org check\n\n")
                  (let* ((batch-md "Batch **markdown** with `code_symbol` intact.")
                         (res-b (macher-agent-test--simulate-gemini-tool-turn
                                 org-buf gemini-batch :steps 1 :stream nil :final-text batch-md))
                         (t1-b (plist-get res-b :turn1-contents))
                         (final-part (aref (plist-get (aref t1-b (1- (length t1-b))) :parts) 0)))
                    ;; Visible Org buffer converted **markdown** -> *markdown*
                    (expect (buffer-string) :to-match "\\*markdown\\*")
                    ;; Wire entry stores raw Markdown, without Org conversion or reasoning leakage
                    (expect (plist-get final-part :text) :to-equal batch-md)
                    (goto-char (point-max))
                    (insert "second batch org turn\n\n")
                    (goto-char (point-max))
                    (let* ((fsm-b2 (gptel-request nil
                                     :dry-run t
                                     :stream nil
                                     :transforms gptel-prompt-transform-functions))
                           (c-b2 (plist-get (plist-get (gptel-fsm-info fsm-b2) :data) :contents)))
                      (expect (seq-subseq c-b2 0 (length t1-b)) :to-equal t1-b))))))
          (when (buffer-live-p org-buf) (kill-buffer org-buf))
          (set-default 'gptel--known-presets orig-presets)
          (set-default 'gptel--known-tools orig-tools)))))

  ;; --------------------------------------------------------------------------
  ;; WIR-04
  ;; --------------------------------------------------------------------------
  (it "WIR-04: reconciles user prompt edits, turn deletions, zero-width tool turns, manual gaps, and ERRS/ABRT rollbacks"
    (macher-agent-test-with-git-workspace (_root ctx _owner-buf
                                                 '(("macher-agent-core.el" . "(defun core () t)\n")))
      (let* ((gptel--known-backends nil)
             (orig-presets (copy-alist (default-value 'gptel--known-presets)))
             (orig-tools (copy-tree (default-value 'gptel--known-tools)))
             (gemini (gptel-make-gemini "WireGemini04" :models '(gemini-3.1-pro-preview) :stream t))
             (chat-buf (generate-new-buffer "*wir04-edits*")))
        (unwind-protect
            (progn
              (with-current-buffer chat-buf
                (setq-local default-directory (macher-agent-context-project-root ctx))
                (markdown-mode)
                (gptel-mode 1)
                (macher-agent-mode 1)
                (setq-local gptel-backend gemini)
                (setq-local gptel-model 'gemini-3.1-pro-preview)
                (setq-local gptel-include-reasoning nil)
                (setq-local gptel-include-tool-results nil)
                (macher-agent-initialize-skills ctx)
                (macher-agent-test--install-wire-ro-preset)

                ;; Turn 1: with pre-tool text + 2 tool calls + final text
                (insert "### @wire-ro first question\n\n")
                (macher-agent-test--simulate-gemini-tool-turn
                 chat-buf gemini :steps 2 :stream t
                 :pre-tool-text "Checking first...\n"
                 :final-text "First final answer.")

                ;; Turn 2: zero-width tool-only turn (empty final text)
                (goto-char (point-max))
                (insert "@wire-ro silent tool turn\n\n")
                (macher-agent-test--simulate-gemini-tool-turn
                 chat-buf gemini :steps 1 :stream t
                 :final-text "")

                ;; 1. Verify Turn 3 sees both Turn 1 and Turn 2 (including zero-width Turn 2 tool step)
                (goto-char (point-max))
                (insert "third question\n\n")
                (goto-char (point-max))
                (let* ((fsm3 (gptel-request nil :dry-run t :stream t
                                            :transforms gptel-prompt-transform-functions))
                       (c3 (plist-get (plist-get (gptel-fsm-info fsm3) :data) :contents)))
                  ;; Turn 1 (6) + Turn 2 (1 user + 2 tool + 1 empty model-final = 4) + Turn 3 user (1) = 11
                  (expect (length c3) :to-equal 11))

                ;; 2. Delete Turn 2's prompt from chat-buf -> must prune Turn 2's hidden zero-width tool loop too!
                (save-excursion
                  (goto-char (point-min))
                  (let ((found (re-search-forward "\\(?:#+[ \t\r\n]*\\)?@wire-ro silent tool turn[\n\r\t ]*" nil t))
                        (mb (match-beginning 0))
                        (me (match-end 0)))
                    (expect found :to-be-truthy)
                    (delete-region mb me)))
                (goto-char (point-max))
                (let* ((fsm-del (gptel-request nil :dry-run t :stream t
                                               :transforms gptel-prompt-transform-functions))
                       (c-del (plist-get (plist-get (gptel-fsm-info fsm-del) :data) :contents)))
                  ;; Turn 2 completely pruned: Turn 1 (6) + Turn 3 user (1) = 7; zero orphaned functionCalls
                  (expect (length c-del) :to-equal 7))

                ;; 3a. Edit Turn 1's user prompt only -> preserves Turn 1's thoughtSignature tool loop
                (save-excursion
                  (goto-char (point-min))
                  (when (search-forward "first question" nil t)
                    (replace-match "edited first question" t t)))
                (goto-char (point-max))
                (let* ((fsm-u (gptel-request nil :dry-run t :stream t
                                             :transforms gptel-prompt-transform-functions))
                       (c-u (plist-get (plist-get (gptel-fsm-info fsm-u) :data) :contents))
                       (u1-txt (plist-get (aref (plist-get (aref c-u 0) :parts) 0) :text))
                       (step1-parts (plist-get (aref c-u 1) :parts)))
                  (expect (length c-u) :to-equal 7)
                  (expect u1-txt :to-equal "edited first question")
                  (expect (cl-some (lambda (p) (plist-get p :thoughtSignature)) step1-parts) :to-be-truthy))

                ;; 3b. Edit ONLY Turn 1's final reply while leaving pre-tool text intact:
                ;; preserves Turn 1's tool loop + thoughtSignatures and updates only f-sp
                (save-excursion
                  (goto-char (point-min))
                  (when (search-forward "First final answer." nil t)
                    (replace-match "Tweaked final answer." t t)))
                (goto-char (point-max))
                (let* ((fsm-fonly (gptel-request nil :dry-run t :stream t
                                                 :transforms gptel-prompt-transform-functions))
                       (c-fonly (plist-get (plist-get (gptel-fsm-info fsm-fonly) :data) :contents))
                       (step1-parts (plist-get (aref c-fonly 1) :parts))
                       (f1-txt (plist-get (aref (plist-get (aref c-fonly 5) :parts) 0) :text)))
                  (expect (length c-fonly) :to-equal 7)
                  (expect (cl-some (lambda (p) (plist-get p :thoughtSignature)) step1-parts) :to-be-truthy)
                  (expect f1-txt :to-equal "Tweaked final answer."))

                ;; 3c. Replace across BOTH pre-tool + final text -> prunes t-sp and updates f-sp cleanly
                (save-excursion
                  (goto-char (point-min))
                  (when (search-forward "Checking first...\nTweaked final answer." nil t)
                    (replace-match "Edited assistant conclusion." t t)))
                (goto-char (point-max))
                (let* ((fsm-ed (gptel-request nil :dry-run t :stream t
                                              :transforms gptel-prompt-transform-functions))
                       (c-ed (plist-get (plist-get (gptel-fsm-info fsm-ed) :data) :contents))
                       (u1-txt (plist-get (aref (plist-get (aref c-ed 0) :parts) 0) :text))
                       (f1-txt (plist-get (aref (plist-get (aref c-ed 1) :parts) 0) :text))
                       (u3-txt (plist-get (aref (plist-get (aref c-ed 2) :parts) 0) :text)))
                  (expect (length c-ed) :to-equal 3)
                  (expect u1-txt :to-equal "edited first question")
                  (expect f1-txt :to-equal "Edited assistant conclusion.")
                  (expect u3-txt :to-equal "third question"))

                ;; 3c-bis. Verify wbuf text and glob search reflect edits & deletions and drop pre-edit/deleted text
                (let* ((wbuf (macher-agent-wire-buffer-for chat-buf nil))
                       (wstr (with-current-buffer wbuf (buffer-string))))
                  (expect wstr :to-match "edited first question")
                  (expect wstr :to-match "Edited assistant conclusion.")
                  (expect wstr :not :to-match "Tweaked final answer.")
                  (expect wstr :not :to-match "silent tool turn")
                  (expect (macher-agent-search-glob chat-buf "Edited assistant conclusion")
                          :to-match "Edited assistant conclusion.")
                  (expect (macher-agent-search-glob chat-buf "Tweaked final answer")
                          :to-match "No matches found")
                  ;; Commit Turn 3, insert a manual gap after f3's nil-type end marker, commit Turn 4, and verify immediate sync
                  (macher-agent-test--simulate-gemini-tool-turn
                   chat-buf gemini :steps 0 :stream t :final-text "Turn three reply.")
                  (goto-char (point-max))
                  (insert "\nManual gap paragraph GAP_TOKEN_4411.\n")
                  (let ((sp (point)))
                    (insert "\n")
                    (add-text-properties sp (point) '(gptel ignore rear-nonsticky (gptel))))
                  (insert "fourth question\n\n")
                  (macher-agent-test--simulate-gemini-tool-turn
                   chat-buf gemini :steps 0 :stream t :final-text "Turn four reply.")
                  (goto-char (point-max))
                  (insert "fifth question\n\n")
                  (goto-char (point-max))
                  (let* ((fsm-gap (gptel-request nil :dry-run t :stream t
                                                 :transforms gptel-prompt-transform-functions))
                         (c-gap (plist-get (plist-get (gptel-fsm-info fsm-gap) :data) :contents))
                         (wstr-gap (with-current-buffer wbuf (buffer-string))))
                    ;; Turn 1 (2) + Turn 3 (2) + Gap (1) + Turn 4 (2) + Turn 5 user (1) = 8
                    (expect (length c-gap) :to-equal 8)
                    (expect wstr-gap :to-match "GAP_TOKEN_4411")
                    (expect (macher-agent-search-glob chat-buf "GAP_TOKEN_4411")
                            :to-match "GAP_TOKEN_4411")))

                ;; 3d. @command redirect + clean-mode tool loop: editing final reply preserves
                ;; both the expanded command prompt on u-sp AND tool thoughtSignatures on t-sp
                (erase-buffer)
                (macher-agent-wire-clear-buffer chat-buf)
                (setf (alist-get 'wir-audit-cmd gptel--known-presets)
                      '(:system "Expanded audit template for $1"
                        :is-command t
                        :tools ("wire_read_tool")))
                (insert "### @wir-audit-cmd core-target\n\n")
                (macher-agent-test--simulate-gemini-tool-turn
                 chat-buf gemini :steps 2 :stream t
                 :final-text "Original command conclusion.")
                (save-excursion
                  (goto-char (point-min))
                  (when (search-forward "Original command conclusion." nil t)
                    (replace-match "Refined command conclusion." t t)))
                (goto-char (point-max))
                (insert "follow-up after command edit\n\n")
                (goto-char (point-max))
                (let* ((fsm-cmd (gptel-request nil :dry-run t :stream t
                                               :transforms gptel-prompt-transform-functions))
                       (c-cmd (plist-get (plist-get (gptel-fsm-info fsm-cmd) :data) :contents))
                       (cmd-u1 (plist-get (aref (plist-get (aref c-cmd 0) :parts) 0) :text))
                       (cmd-s1-parts (plist-get (aref c-cmd 1) :parts))
                       (cmd-f1 (plist-get (aref (plist-get (aref c-cmd 5) :parts) 0) :text)))
                  (expect (length c-cmd) :to-equal 7)
                  (expect cmd-u1 :to-equal "Expanded audit template for core-target")
                  (expect (cl-some (lambda (p) (plist-get p :thoughtSignature)) cmd-s1-parts) :to-be-truthy)
                  (expect cmd-f1 :to-equal "Refined command conclusion."))

                ;; 4. Simulate aborted mid-turn request: uncommitted shadow text must roll back on ABRT
                (let* ((wbuf (macher-agent-wire-buffer-for chat-buf nil))
                       (size-before (with-current-buffer wbuf (buffer-size)))
                       (abrt-fsm (gptel-make-fsm :table (copy-alist gptel-send--transitions)
                                                 :handlers (copy-alist gptel-send--handlers))))
                  (cl-letf (((symbol-function 'gptel-curl-get-response) #'ignore))
                    (goto-char (point-max))
                    (gptel-request nil :stream t :transforms gptel-prompt-transform-functions :fsm abrt-fsm)
                    (expect (> (with-current-buffer wbuf (buffer-size)) size-before) :to-be t)
                    (gptel--fsm-transition abrt-fsm 'ABRT)
                    (expect (with-current-buffer wbuf (buffer-size)) :to-equal size-before))

                  ;; 5. Full erase-buffer + new prompt prunes all shadow spans cleanly
                  (erase-buffer)
                  (insert "fresh post-erase prompt\n\n")
                  (goto-char (point-max))
                  (let* ((fsm-er (gptel-request nil :dry-run t :stream t
                                                :transforms gptel-prompt-transform-functions))
                         (c-er (plist-get (plist-get (gptel-fsm-info fsm-er) :data) :contents)))
                    (expect (macher-agent-wire-has-spans-p chat-buf) :to-be nil)
                    (expect (length c-er) :to-equal 1)))))
          (when (buffer-live-p chat-buf) (kill-buffer chat-buf))
          (set-default 'gptel--known-presets orig-presets)
          (set-default 'gptel--known-tools orig-tools)))))

  ;; --------------------------------------------------------------------------
  ;; WIR-05
  ;; --------------------------------------------------------------------------
  (it "WIR-05: fast-fails on cross-backend switches, clones shadow wire in branch-chat, and truncates single oversized turns"
    (macher-agent-test-with-git-workspace (_root ctx _owner-buf
                                                 '(("macher-agent-core.el" . ";; SENTINEL_QUANTUM_TOKEN_98765\n(defun core () t)\n")))
      (let* ((gptel--known-backends nil)
             (orig-presets (copy-alist (default-value 'gptel--known-presets)))
             (orig-tools (copy-tree (default-value 'gptel--known-tools)))
             (gemini (gptel-make-gemini "WireGem05" :models '(gemini-3.1-pro-preview) :stream t))
             (openai (gptel-make-openai "WireOAI05" :host "localhost" :models '(gpt-4o) :stream nil))
             (chat-buf (generate-new-buffer "*wir05-main*"))
             (branch-buf nil))
        (unwind-protect
            (progn
              (with-current-buffer chat-buf
                (setq-local default-directory (macher-agent-context-project-root ctx))
                (markdown-mode)
                (gptel-mode 1)
                (macher-agent-mode 1)
                (setq-local gptel-backend gemini)
                (setq-local gptel-model 'gemini-3.1-pro-preview)
                (macher-agent-initialize-skills ctx)
                (macher-agent-test--install-wire-ro-preset)

                ;; Turn 1 reads SENTINEL_QUANTUM_TOKEN_98765 into hidden shadow buffer only
                (insert "### @wire-ro read core file\n\n")
                (macher-agent-test--simulate-gemini-tool-turn
                 chat-buf gemini :steps 1 :stream t
                 :final-text "File inspected.")
                (expect (buffer-string) :not :to-match "SENTINEL_QUANTUM_TOKEN_98765")

                ;; 1. Branch chat clones shadow wire buffer with independent markers
                (save-window-excursion
                  (setq branch-buf (macher-agent-branch-chat "*wir05-branch*")))
                (expect (macher-agent-wire-has-spans-p branch-buf) :to-be t)
                (expect (eq (macher-agent-wire-buffer-for branch-buf nil)
                            (macher-agent-wire-buffer-for chat-buf nil))
                        :to-be nil)

                ;; 2. Switching chat-buf to OpenAI Chat clears shadow wire buffer and parses orig-buf cleanly
                (setq-local gptel-backend openai)
                (setq-local gptel-model 'gpt-4o)
                (goto-char (point-max))
                (insert "continue on openai\n\n")
                (goto-char (point-max))
                (let* ((fsm-oai (gptel-request nil :dry-run t :stream nil
                                               :transforms gptel-prompt-transform-functions))
                       (msgs (macher-agent-existing-prompts-from-data
                              (plist-get (gptel-fsm-info fsm-oai) :data))))
                  (expect (macher-agent-wire-has-spans-p chat-buf) :to-be nil)
                  (expect (length msgs) :to-equal 3)
                  (expect (plist-get (nth 0 msgs) :content) :to-equal "read core file")
                  (expect (plist-get (nth 1 msgs) :content) :to-equal "File inspected.")
                  (expect (plist-get (nth 2 msgs) :content) :to-equal "continue on openai"))

                ;; 3. Branch buffer on Gemini still has untouched thoughtSignature on its cloned wire spans
                (with-current-buffer branch-buf
                  (goto-char (point-max))
                  (insert "continue on gemini branch\n\n")
                  (goto-char (point-max))
                  (let* ((fsm-br (gptel-request nil :dry-run t :stream t
                                                :transforms gptel-prompt-transform-functions))
                         (br-json (json-serialize (plist-get (gptel-fsm-info fsm-br) :data)
                                                  :null-object :null :false-object :json-false)))
                    (expect br-json :to-match "thoughtSignature")))

                ;; 4. Truncates even a single oversized prior turn and recalls hidden shadow tool output via glob search
                (setq-local gptel-backend gemini)
                (setq-local gptel-model 'gemini-3.1-pro-preview)
                (let ((orig-cw (get 'gemini-3.1-pro-preview :context-window)))
                  (put 'gemini-3.1-pro-preview :context-window 0.03)
                  (unwind-protect
                      (progn
                        (erase-buffer)
                  (macher-agent-wire-clear-buffer chat-buf)
                  (insert "### @wire-ro read sentinel\n\n")
                  (macher-agent-test--simulate-gemini-tool-turn
                   chat-buf gemini :steps 2 :stream t :final-text "Turn one done.")
                  (goto-char (point-max))
                  (insert "recall SENTINEL_QUANTUM_TOKEN_98765\n\n")
                  (goto-char (point-max))
                  (let* ((fsm-zm (gptel-request nil :dry-run t :stream t
                                                :transforms gptel-prompt-transform-functions))
                         (zm-info (gptel-fsm-info fsm-zm))
                         (zm-contents (plist-get (plist-get zm-info :data) :contents))
                         (alert-text (plist-get (aref (plist-get (aref zm-contents 0) :parts) 0) :text))
                         (hbounds (macher-agent-wire-horizon-bounds chat-buf 120))
                         (recall (macher-agent-search-dispatch
                                  "SENTINEL_QUANTUM_TOKEN_98765" chat-buf)))
                    ;; Single oversized historical turn replaced by synthetic alert + active user prompt (= 2 entries)
                    (expect (length zm-contents) :to-equal 2)
                    (expect alert-text :to-match "SYSTEM ALERT: macher-agent truncated")
                    (expect alert-text :to-match "search_conversation_history")
                    (expect macher-agent-wire-horizon-turn-id :to-equal 1)
                    (expect macher-agent-wire-horizon-lines-deleted :to-be-greater-than 0)
                    (expect (plist-get hbounds :wire-managed) :to-be t)
                    (expect (plist-get hbounds :offset) :to-be-greater-than 1)
                    (expect recall :to-match "SENTINEL_QUANTUM_TOKEN_98765")))
                    (put 'gemini-3.1-pro-preview :context-window orig-cw)))

                ;; 5. Mid-turn macher-agent-wire-clear-buffer (such as mid-turn backend switch)
                ;; resets active FSM shadow offsets without signaling args-out-of-range at DONE
                (erase-buffer)
                (macher-agent-wire-clear-buffer chat-buf)
                (insert "### @wire-ro seed initial shadow history\n\n")
                (macher-agent-test--simulate-gemini-tool-turn
                 chat-buf gemini :steps 1 :stream t :final-text "Seeded.")
                (goto-char (point-max))
                (insert "@wire-ro mid-turn clear test\n\n")
                (goto-char (point-max))
                (let ((mid-fsm (gptel-make-fsm :table (copy-alist gptel-send--transitions)
                                               :handlers (copy-alist gptel-send--handlers))))
                  (cl-letf (((symbol-function 'gptel-curl-get-response)
                             (lambda (f)
                               (let ((inf (gptel-fsm-info f)))
                                 (unless (plist-get inf :uuid)
                                   (setf (gptel-fsm-info f)
                                         (nconc (list :uuid "mid-uuid"
                                                      :callback #'gptel-curl--stream-insert-response)
                                                inf)))))))
                    (gptel-request nil :stream t :transforms gptel-prompt-transform-functions :fsm mid-fsm)
                    (expect (gptel-fsm-state mid-fsm) :to-equal 'WAIT)
                    ;; Clear wire buffer while turn is in flight (erasing wbuf back to point-max = 1)
                    (macher-agent-wire-clear-buffer chat-buf)
                    (let* ((inf (gptel-fsm-info mid-fsm))
                           (cb (plist-get inf :callback))
                           (step-resp
                            (list :candidates
                                  (vector (list :content
                                                (list :role "model"
                                                      :parts (vector (list :functionCall
                                                                           (list :name "wire_read_tool"
                                                                                 :args (list :path "macher-agent-core.el"))
                                                                           :id "call_mid_1")))
                                                :finishReason "STOP"))))
                           (final-resp
                            (list :candidates
                                  (vector (list :content
                                                (list :role "model"
                                                      :parts (vector (list :text "Completed after mid-turn clear.")))
                                                :finishReason "STOP")))))
                      (plist-put inf :http-status "200")
                      (plist-put inf :status "HTTP/2 200")
                      (gptel--fsm-transition mid-fsm)
                      (gptel--parse-response gemini step-resp inf 'include)
                      (gptel--fsm-transition mid-fsm)
                      (expect (gptel-fsm-state mid-fsm) :to-equal 'WAIT)
                      ;; Ensure intra-turn WAIT did not re-arm partial turn capture
                      (expect (plist-get (gptel-fsm-info mid-fsm) :macher-agent-turn-started) :to-be nil)
                      (plist-put inf :http-status "200")
                      (plist-put inf :status "HTTP/2 200")
                      (gptel--fsm-transition mid-fsm)
                      (let ((txt (gptel--parse-response gemini final-resp inf 'include)))
                        (when txt (funcall cb txt inf))
                        (funcall cb t inf))
                      (gptel--fsm-transition mid-fsm)
                      (expect (gptel-fsm-state mid-fsm) :to-equal 'DONE)))
                  ;; Next fresh turn records shadow wire spans normally again
                  (goto-char (point-max))
                  (insert "@wire-ro fresh turn after clear\n\n")
                  (macher-agent-test--simulate-gemini-tool-turn
                   chat-buf gemini :steps 1 :stream t :final-text "Recovered cleanly.")
                  (expect (macher-agent-wire-has-spans-p chat-buf) :to-be t))))
          (when (buffer-live-p chat-buf) (kill-buffer chat-buf))
          (when (buffer-live-p branch-buf) (kill-buffer branch-buf))
          (set-default 'gptel--known-presets orig-presets)
          (set-default 'gptel--known-tools orig-tools)))))

  ;; --------------------------------------------------------------------------
  ;; WIR-06
  ;; --------------------------------------------------------------------------
  (it "WIR-06: validates over-the-wire Turn 2 INIT improvements against old HEAD and clean Emacs subprocesses"
    (let* ((new-dir macher-agent-test-root-dir)
           (wire-dir (file-name-directory (locate-library "macher-agent-wire")))
           (installed-lib (locate-library
                           "macher-agent" nil
                           (cl-remove-if
                            (lambda (p)
                              (or (not (stringp p))
                                  (string-empty-p p)
                                  (not (file-name-absolute-p p))
                                  (ignore-errors (file-equal-p p new-dir))))
                            load-path)))
           (installed-dir (and installed-lib (file-name-directory installed-lib)))
           (gptel-dir (file-name-directory (locate-library "gptel")))
           (emacs-bin (expand-file-name invocation-name invocation-directory))
           (sim-script (make-temp-file "macher-wire-sim-" nil ".el")))
      (unwind-protect
          (progn
            ;; Write standalone simulation script runnable identically in old installed/HEAD and new workspace
            (with-temp-file sim-script
              (insert
               ";;; macher-wire-sim.el --- Wire benchmark -*- lexical-binding: t; -*-\n"
               "(require 'cl-lib)\n"
               "(require 'json)\n"
               "(require 'subr-x)\n"
               "(require 'gptel)\n"
               "(require 'gptel-gemini)\n"
               "(require 'macher-agent)\n"
               "(unless (getenv \"WIRE_BENCH_DISABLE_SHADOW\")\n"
               "  (require 'macher-agent-wire nil t))\n"
               "(macher-agent-install)\n"
               "(when (getenv \"WIRE_BENCH_DISABLE_SHADOW\")\n"
               "  (setq macher-agent-wire-buffer-mode nil))\n"
               "(defun wire-bench-common-prefix (s1 s2)\n"
               "  (let ((len (min (length s1) (length s2))) (i 0))\n"
               "    (while (and (< i len) (eq (aref s1 i) (aref s2 i))) (setq i (1+ i)))\n"
               "    i))\n"
               "(let* ((ws-dir (file-name-as-directory (file-truename (make-temp-file \"wire-bench-ws-\" t))))\n"
               "       (core-file (expand-file-name \"macher-agent-core.el\" ws-dir))\n"
               "       (gptel--known-backends nil)\n"
               "       (backend (gptel-make-gemini \"BenchGemini\" :models '(gemini-3.1-pro-preview) :stream t))\n"
               "       (buf (generate-new-buffer \"*wire-bench-chat*\"))\n"
               "       (turn1-wire-json nil)\n"
               "       (turn2-wire-json nil))\n"
               "  (unwind-protect\n"
               "      (progn\n"
               "        (call-process \"git\" nil nil nil \"-C\" ws-dir \"init\" \"-q\")\n"
               "        (with-temp-file core-file\n"
               "          (dotimes (ln 360)\n"
               "            (insert (format \";; Line %03d: directive configuration and session state payload padding\\n\" (1+ ln)))))\n"
               "        (with-current-buffer buf\n"
               "          (setq-local default-directory ws-dir)\n"
               "          (text-mode)\n"
               "          (gptel-mode 1)\n"
               "          (macher-agent-mode 1)\n"
               "          (setq-local gptel-backend backend)\n"
               "          (setq-local gptel-model 'gemini-3.1-pro-preview)\n"
               "          (setq-local gptel-stream t)\n"
               "          (setq-local gptel-use-curl t)\n"
               "          (setq-local gptel-log-level nil)\n"
               "          (let ((rt (gptel-make-tool :name \"wire_read_tool\" :description \"Read slice\" :category \"perception\" :include nil :args '((:name \"path\" :type \"string\") (:name \"offset\" :type \"integer\" :optional t) (:name \"limit\" :type \"integer\" :optional t) (:name \"show_line_numbers\" :type \"boolean\" :optional t)) :function (lambda (p &optional _o _l _s) (with-temp-buffer (insert-file-contents p) (buffer-string))))))\n"
               "            (macher-agent-register-tool-in-gptel-tables rt \"perception\")\n"
               "            (setf (alist-get 'wire-ro gptel--known-presets) '(:system \"Read-only inspector.\" :tools (\"wire_read_tool\"))))\n"
               "          (if (getenv \"WIRE_BENCH_VERBOSE_UI\")\n"
               "              (progn\n"
               "                (setq-local gptel-include-reasoning t)\n"
               "                (setq-local gptel-include-tool-results t))\n"
               "            (setq-local gptel-include-reasoning nil)\n"
               "            (setq-local gptel-include-tool-results nil))\n"
               "          (insert \"### @wire-ro inspect current directives across macher-agent-core.el\\n\\n\")\n"
               "          (goto-char (point-max))\n"
               "          (let ((fsm1 (gptel-make-fsm :table (copy-alist gptel-send--transitions)\n"
               "                                      :handlers (copy-alist gptel-send--handlers))))\n"
               "            (cl-letf (((symbol-function 'gptel-curl-get-response)\n"
               "                       (lambda (f)\n"
               "                         (let ((inf (gptel-fsm-info f)))\n"
               "                           (unless (plist-get inf :uuid)\n"
               "                             (setf (gptel-fsm-info f)\n"
               "                                   (nconc (list :uuid \"bench-uuid\")\n"
               "                                          (unless (plist-get inf :callback)\n"
               "                                            (list :callback #'gptel-curl--stream-insert-response))\n"
               "                                          inf)))))))\n"
               "              (gptel-request nil :stream t :transforms gptel-prompt-transform-functions :fsm fsm1)\n"
               "              (dotimes (idx 9)\n"
               "                (let* ((step (1+ idx))\n"
               "                       (cid (format \"call_%d\" (+ 3712240795627520620 step)))\n"
               "                       (sig (format \"Ev8ICvwIAWkUfRM7dMrKIKpjVhFOv0Amrg_S%02d_%s==\" step (make-string 64 ?X)))\n"
               "                       (th (format \"**Inspecting Current Directives (Step %d)**\\n\\n Focusing on active runtime slice %d...\\n\\n\" step step))\n"
               "                       (resp (list :candidates\n"
               "                                   (vector (list :content\n"
               "                                                 (list :role \"model\"\n"
               "                                                       :parts (vector (list :text th :thought t)\n"
               "                                                                      (list :functionCall\n"
               "                                                                            (list :name \"wire_read_tool\"\n"
               "                                                                                  :args (list :path \"macher-agent-core.el\"\n"
               "                                                                                              :offset (1+ (* idx 40))\n"
               "                                                                                              :limit 40\n"
               "                                                                                              :show_line_numbers t))\n"
               "                                                                            :id cid\n"
               "                                                                            :thoughtSignature sig)\n"
               "                                                                      (list :text \"\")))\n"
               "                                                 :finishReason \"STOP\"))))\n"
               "                       (inf (gptel-fsm-info fsm1))\n"
               "                       (cb (plist-get inf :callback)))\n"
               "                  (plist-put inf :http-status \"200\")\n"
               "                  (plist-put inf :status \"HTTP/2 200\")\n"
               "                  (gptel--fsm-transition fsm1)\n"
               "                  (gptel--parse-response backend resp inf 'include)\n"
               "                  (when (plist-get inf :reasoning)\n"
               "                    (funcall cb (cons 'reasoning (plist-get inf :reasoning)) inf)\n"
               "                    (plist-put inf :reasoning nil)\n"
               "                    (funcall cb '(reasoning . t) inf)\n"
               "                    (plist-put inf :reasoning-block 'done))\n"
               "                  (gptel--fsm-transition fsm1)))\n"
               "              (let* ((fsig (concat \"FinalSig_\" (make-string 64 ?Y) \"==\"))\n"
               "                     (fresp (list :candidates\n"
               "                                  (vector (list :content\n"
               "                                                (list :role \"model\"\n"
               "                                                      :parts (vector (list :text \"**Finalising Plan**\\n\\nAll 9 slices read.\\n\\n\" :thought t)\n"
               "                                                                     (list :text \"Here is the initial plan based on all nine slices.\" :thoughtSignature fsig)))\n"
               "                                                :finishReason \"STOP\"))))\n"
               "                     (inf (gptel-fsm-info fsm1))\n"
               "                     (cb (plist-get inf :callback)))\n"
               "                (plist-put inf :http-status \"200\")\n"
               "                (plist-put inf :status \"HTTP/2 200\")\n"
               "                (gptel--fsm-transition fsm1)\n"
               "                (let ((txt (gptel--parse-response backend fresp inf 'include)))\n"
               "                  (when (plist-get inf :reasoning)\n"
               "                    (funcall cb (cons 'reasoning (plist-get inf :reasoning)) inf)\n"
               "                    (plist-put inf :reasoning nil)\n"
               "                    (funcall cb '(reasoning . t) inf)\n"
               "                    (plist-put inf :reasoning-block 'done))\n"
               "                  (when txt (funcall cb txt inf))\n"
               "                  (funcall cb t inf))\n"
               "                (setq turn1-wire-json\n"
               "                      (gptel--json-encode (plist-get (plist-get (gptel-fsm-info fsm1) :data) :contents)))\n"
               "                (gptel--fsm-transition fsm1)))\n"
               "            ;; Turn 2: user sends follow-up via gptel-send / INIT -> WAIT\n"
               "            (goto-char (point-max))\n"
               "            (insert \"@wire-ro confirm whether TYPE->TPRE->TOOL->TRET->WAIT stays unchanged\\n\\n\")\n"
               "            (goto-char (point-max))\n"
               "            (let ((fsm2 (gptel-make-fsm :table (copy-alist gptel-send--transitions)\n"
               "                                        :handlers (copy-alist gptel-send--handlers))))\n"
               "              (cl-letf (((symbol-function 'gptel-curl-get-response)\n"
               "                         (lambda (f)\n"
               "                           (setq turn2-wire-json\n"
               "                                 (gptel--json-encode (plist-get (plist-get (gptel-fsm-info f) :data) :contents))))))\n"
               "                (gptel-request nil :stream t :transforms gptel-prompt-transform-functions :fsm fsm2)))\n"
               "            (let* ((t1-vec (json-parse-string turn1-wire-json :object-type 'plist))\n"
               "                   (t2-vec (json-parse-string turn2-wire-json :object-type 'plist))\n"
               "                   (cp (wire-bench-common-prefix turn1-wire-json turn2-wire-json))\n"
               "                   (sigs 0) (thoughts 0) (leaked-thoughts 0) (replayed-tool-calls 0))\n"
               "              (dotimes (i (1- (length t2-vec)))\n"
               "                (let ((parts (plist-get (aref t2-vec i) :parts)))\n"
               "                  (cl-loop for p across parts do\n"
               "                           (when (plist-get p :thoughtSignature) (cl-incf sigs))\n"
               "                           (when (plist-get p :functionCall) (cl-incf replayed-tool-calls))\n"
               "                           (when (eq (plist-get p :thought) t) (cl-incf thoughts))\n"
               "                           (when (and (stringp (plist-get p :text))\n"
               "                                      (or (string-prefix-p \"**Inspecting\" (plist-get p :text))\n"
               "                                          (string-prefix-p \"**Finalising\" (plist-get p :text)))\n"
               "                                      (not (eq (plist-get p :thought) t)))\n"
               "                             (cl-incf leaked-thoughts)))))\n"
               "              (prin1 (list :has-shadow-wire (and (fboundp 'macher-agent-wire-horizon-bounds)\n"
               "                                                 (bound-and-true-p macher-agent-wire-buffer-mode) t)\n"
               "                           :turn1-contents-bytes (length turn1-wire-json)\n"
               "                           :turn2-contents-bytes (length turn2-wire-json)\n"
               "                           :common-prefix-bytes cp\n"
               "                           :prefix-retention-pct (* 100.0 (/ (float cp) (max 1 (1- (length turn1-wire-json)))))\n"
               "                           :turn1-entries (length t1-vec)\n"
               "                           :turn2-entries (length t2-vec)\n"
               "                           :replayed-tool-calls replayed-tool-calls\n"
               "                           :preserved-signatures sigs\n"
               "                           :preserved-thoughts thoughts\n"
               "                           :downgraded-thoughts leaked-thoughts\n"
               "                           :user-buf-chars (buffer-size buf)\n"
               "                           :shadow-buf-chars (if (fboundp 'macher-agent-wire-total-chars)\n"
               "                                                 (macher-agent-wire-total-chars buf)\n"
               "                                               0))))\n"
               "            (terpri))))\n"
               "    (when (buffer-live-p buf) (kill-buffer buf))\n"
               "    (ignore-errors (delete-directory ws-dir t))))\n"))

            (cl-labels ((run-bench (load-root &optional verbose-ui disable-shadow extra-wire-dir)
                          (unless (file-exists-p (expand-file-name "macher-agent.el" load-root))
                            (when (not (file-exists-p (expand-file-name "macher-agent.elc" load-root)))
                              (error "load-root missing macher-agent.el: %S (files=%S)"
                                     (abbreviate-file-name load-root)
                                     (ignore-errors (directory-files load-root)))))
                          (with-temp-buffer
                            (let* ((env process-environment)
                                   (_ (when verbose-ui
                                        (setq env (cons "WIRE_BENCH_VERBOSE_UI=1" env))))
                                   (_ (when disable-shadow
                                        (setq env (cons "WIRE_BENCH_DISABLE_SHADOW=1" env))))
                                   (process-environment env)
                                   (args (append
                                          (list "-Q" "--batch"
                                                "-L" (directory-file-name load-root))
                                          (when (and extra-wire-dir (file-directory-p extra-wire-dir))
                                            (list "-L" (directory-file-name extra-wire-dir)))
                                          (list "-L" (directory-file-name gptel-dir)
                                                "--eval" "(setq load-prefer-newer t)"
                                                "-l" sim-script)))
                                   (code (apply #'call-process
                                                emacs-bin nil (current-buffer) nil args)))
                              (unless (= code 0)
                                (error "Bench subprocess failed (%s): %s" code (buffer-string)))
                              (goto-char (point-max))
                              (backward-sexp 1)
                              (read (current-buffer))))))
              (let* ((legacy-installed
                      (and installed-dir
                           (let ((core-el (expand-file-name "macher-agent-core.el" installed-dir)))
                             (and (file-exists-p core-el)
                                  (with-temp-buffer
                                    (insert-file-contents core-el)
                                    (not (search-forward "macher-agent-wire-buffer-mode" nil t)))))))
                     (old-default (if legacy-installed
                                      (run-bench installed-dir nil t nil)
                                    (run-bench new-dir nil t nil)))
                     (old-verbose (if legacy-installed
                                      (run-bench installed-dir t t nil)
                                    (run-bench new-dir t t nil)))
                     (new-default (run-bench new-dir nil nil wire-dir))
                     (new-verbose (run-bench new-dir t nil wire-dir)))
                ;; Old / legacy assertions (both default and input_diff.txt verbose modes)
                (expect (plist-get old-default :has-shadow-wire) :to-be nil)
                (expect (plist-get old-default :replayed-tool-calls) :to-equal 0)
                (expect (plist-get old-default :preserved-signatures) :to-equal 0)
                (expect (plist-get old-default :preserved-thoughts) :to-equal 0)
                (expect (< (plist-get old-default :common-prefix-bytes) 100) :to-be t)

                ;; Under input_diff.txt settings (reasoning=t, tool-results=t), all 10 thoughts downgrade
                ;; into visible model speech, 0 signatures survive, and user buffer bloats >25k chars!
                (expect (plist-get old-verbose :downgraded-thoughts) :to-equal 10)
                (expect (plist-get old-verbose :preserved-signatures) :to-equal 0)
                (expect (plist-get old-verbose :preserved-thoughts) :to-equal 0)
                (expect (plist-get old-verbose :replayed-tool-calls) :to-equal 9)
                (expect (< (plist-get old-verbose :common-prefix-bytes) 100) :to-be t)
                (expect (> (plist-get old-verbose :user-buf-chars) 25000) :to-be t)

                ;; New Shadow Wire assertions (100% lossless prefix + tiny user buffer in default clean mode!)
                (dolist (nm (list new-default new-verbose))
                  (expect (plist-get nm :has-shadow-wire) :to-be t)
                  (expect (plist-get nm :replayed-tool-calls) :to-equal 9)
                  (expect (plist-get nm :preserved-signatures) :to-equal 10)
                  (expect (plist-get nm :preserved-thoughts) :to-equal 10)
                  (expect (plist-get nm :downgraded-thoughts) :to-equal 0)
                  (expect (plist-get nm :common-prefix-bytes)
                          :to-equal (1- (plist-get nm :turn1-contents-bytes)))
                  (expect (plist-get nm :turn2-entries) :to-equal 21))
                (expect (< (plist-get new-default :user-buf-chars) 300) :to-be t))))
        (ignore-errors (delete-file sim-script)))))

  ;; --------------------------------------------------------------------------
  ;; WIR-07
  ;; --------------------------------------------------------------------------
  (it "WIR-07: pins quantised compaction epochs, deduplicates wire tool results without mutating wbuf, and handles gap/backend/char edge cases"
    (macher-agent-test-with-git-workspace (_root ctx _owner-buf
                                                 '(("macher-agent-core.el" . ";; SENTINEL_DUP_TOOL_7788\n(defun core () t)\n")))
      (let* ((gptel--known-backends nil)
             (orig-presets (copy-alist (default-value 'gptel--known-presets)))
             (orig-tools (copy-tree (default-value 'gptel--known-tools)))
             (gemini (gptel-make-gemini "WireGem07" :models '(gemini-3.1-pro-preview gemini-large) :stream t))
             (openai (gptel-make-openai "WireOAI07" :host "localhost" :models '(gpt-4o) :stream nil))
             (chat-buf (generate-new-buffer "*wir07-kv*")))
        (unwind-protect
            (progn
              (with-current-buffer chat-buf
                (setq-local default-directory (macher-agent-context-project-root ctx))
                (markdown-mode)
                (gptel-mode 1)
                (macher-agent-mode 1)
                (setq-local gptel-backend gemini)
                (setq-local gptel-model 'gemini-3.1-pro-preview)
                (setq-local gptel-include-reasoning nil)
                (setq-local gptel-include-tool-results nil)
                (macher-agent-initialize-skills ctx)
                (macher-agent-test--install-wire-ro-preset)

                ;; 1. Quantised compaction ratio pins horizon and alert across consecutive turns
                (let ((macher-agent-context-compaction-ratio 0.25)
                      (macher-agent-max-duplicate-tools 0)
                      (orig-cw-small (get 'gemini-3.1-pro-preview :context-window))
                      (orig-cw-large (get 'gemini-large :context-window)))
                  (put 'gemini-3.1-pro-preview :context-window 0.2)
                  (put 'gemini-large :context-window 125)
                  (unwind-protect
                      (progn
                  (dotimes (i 3)
                    (goto-char (point-max))
                    (insert (format "### prompt %d with topic alpha_%d\n\n" (1+ i) (1+ i)))
                    (macher-agent-test--simulate-gemini-tool-turn
                     chat-buf gemini :steps 0 :stream t
                     :final-text (format "Reply %d covering details_alpha_%d_padding_for_budget." (1+ i) (1+ i))))
                  (goto-char (point-max))
                  (insert "turn 6 query\n\n")
                  (goto-char (point-max))
                  (let* ((fsm6 (gptel-request nil :dry-run t :stream t
                                              :transforms gptel-prompt-transform-functions))
                         (c6 (plist-get (plist-get (gptel-fsm-info fsm6) :data) :contents))
                         (alert6 (plist-get (aref (plist-get (aref c6 0) :parts) 0) :text))
                         (h-tid6 macher-agent-wire-horizon-turn-id)
                         (h-lines6 macher-agent-wire-horizon-lines-deleted)
                         (prefix6 (cl-subseq c6 0 (1- (length c6)))))
                    (expect h-tid6 :not :to-be nil)
                    (expect h-lines6 :to-be-greater-than 0)
                    (expect alert6 :to-match "SYSTEM ALERT: macher-agent truncated")
                    ;; Commit turn 6 and inspect turn 7 while remaining below max-chars:
                    ;; pinned horizon, line count, and prefix must stay byte-identical!
                    (macher-agent-test--simulate-gemini-tool-turn
                     chat-buf gemini :steps 0 :stream t :final-text "Reply 6 short.")
                    (goto-char (point-max))
                    (insert "turn 7 query\n\n")
                    (goto-char (point-max))
                    (let* ((fsm7 (gptel-request nil :dry-run t :stream t
                                                :transforms gptel-prompt-transform-functions))
                           (c7 (plist-get (plist-get (gptel-fsm-info fsm7) :data) :contents))
                           (prefix7 (cl-subseq c7 0 (length prefix6))))
                      (expect macher-agent-wire-horizon-turn-id :to-equal h-tid6)
                      (expect macher-agent-wire-horizon-lines-deleted :to-equal h-lines6)
                      (expect prefix7 :to-equal prefix6))

                    ;; Switching to larger model budget clears stale horizon in Step 55 before Step 75
                    (setq-local gptel-model 'gemini-large)
                    (goto-char (point-max))
                    (let* ((fsm-lg (gptel-request nil :dry-run t :stream t
                                                  :transforms gptel-prompt-transform-functions))
                           (c-lg (plist-get (plist-get (gptel-fsm-info fsm-lg) :data) :contents)))
                      (expect macher-agent-wire-horizon-turn-id :to-be nil)
                      (expect (plist-get (aref (plist-get (aref c-lg 0) :parts) 0) :text)
                              :not :to-match "SYSTEM ALERT"))))
                    (put 'gemini-3.1-pro-preview :context-window orig-cw-small)
                    (put 'gemini-large :context-window orig-cw-large)))

                ;; 2. Epoch-pinned wire deduplication on Gemini thinking turns + Zero-Mem recall
                (erase-buffer)
                (macher-agent-wire-clear-buffer chat-buf)
                (setq-local gptel-model 'gemini-3.1-pro-preview)
                (let* ((wbuf (macher-agent-wire-buffer-for chat-buf t))
                       (macher-agent-max-duplicate-tools 1)
                       (macher-agent-context-compaction-ratio 0.25)
                       (big-out (concat "SENTINEL_DUP_TOOL_7788 " (make-string 220 ?x)))
                       (mk-gem-tool-turn
                        (lambda (tid-num args-plist)
                          (let ((ub (point-max)))
                            (insert (format "### check %d\n\n" tid-num))
                            (let ((ue (point-max))
                                  (rb (point-max)))
                              (insert (format "Done %d.\n\n" tid-num))
                              (let ((re (point-max))
                                    (u-ent (list (list :role "user"
                                                       :parts (vector (list :text (format "check %d" tid-num))))))
                                    (t-ent (list (list :role "model"
                                                       :parts (vector (list :text "thinking" :thought t)
                                                                      (list :functionCall
                                                                            (list :name "read_file_in_workspace"
                                                                                  :args args-plist)
                                                                            :thoughtSignature "SIG")))
                                                 (list :role "user"
                                                       :parts (vector (list :functionResponse
                                                                            (list :name "read_file_in_workspace"
                                                                                  :response (list :name "read_file_in_workspace"
                                                                                                  :content big-out)))))))
                                    (f-ent (list (list :role "model"
                                                       :parts (vector (list :text (format "Done %d." tid-num)))))))
                                (let ((ubm (copy-marker ub nil)) (uem (copy-marker ue nil))
                                      (rbm (copy-marker rb nil)) (rem (copy-marker re nil)))
                                  (with-current-buffer wbuf
                                    (let ((inhibit-read-only t) (inhibit-modification-hooks t))
                                      (goto-char (point-max))
                                      (let ((p0 (point)))
                                        (insert (format "### check %d\n\n" tid-num))
                                        (macher-agent-wire-annotate-shadow-span
                                         wbuf p0 (point)
                                         (list 'macher-agent-turn-id tid-num
                                               'macher-agent-span-kind 'user-prompt
                                               'macher-agent-wire-entries u-ent
                                               'macher-agent-wire-backend-type 'gptel-gemini
                                               'macher-agent-wire-chars (macher-agent-wire-estimate-chars u-ent)
                                               'macher-agent-orig-beg ubm 'macher-agent-orig-end uem
                                               'macher-agent-orig-nonempty t
                                               'macher-agent-norm-hash (macher-agent-wire-norm-hash chat-buf ubm uem))))
                                      (let ((p1 (point)))
                                        (insert (format "``` tool (read_file_in_workspace)\n%s\n```\n\n" big-out))
                                        (macher-agent-wire-annotate-shadow-span
                                         wbuf p1 (point)
                                         (list 'macher-agent-turn-id tid-num
                                               'macher-agent-span-kind 'tool-step
                                               'macher-agent-wire-entries t-ent
                                               'macher-agent-wire-backend-type 'gptel-gemini
                                               'macher-agent-wire-chars (macher-agent-wire-estimate-chars t-ent)
                                               'macher-agent-orig-beg rbm 'macher-agent-orig-end rbm
                                               'macher-agent-orig-nonempty nil
                                               'macher-agent-norm-hash (sxhash-equal ""))))
                                      (let ((p2 (point)))
                                        (insert (format "Done %d.\n\n" tid-num))
                                        (put-text-property p2 (point) 'gptel 'response)
                                        (macher-agent-wire-annotate-shadow-span
                                         wbuf p2 (point)
                                         (list 'macher-agent-turn-id tid-num
                                               'macher-agent-span-kind 'model-final
                                               'macher-agent-wire-entries f-ent
                                               'macher-agent-wire-backend-type 'gptel-gemini
                                               'macher-agent-wire-chars (macher-agent-wire-estimate-chars f-ent)
                                               'macher-agent-orig-beg rbm 'macher-agent-orig-end rem
                                               'macher-agent-orig-nonempty t
                                               'macher-agent-norm-hash (macher-agent-wire-norm-hash chat-buf rbm rem)))))))))))))
                  ;; Two identical tool calls with reordered :args keys -> deduplication keeps Turn 2, omits Turn 1
                  (funcall mk-gem-tool-turn 1 '(:path "a.el" :limit 10))
                  (funcall mk-gem-tool-turn 2 '(:limit 10 :path "a.el"))
                  (setq-local macher-agent-wire-turn-counter 2)
                  (setq-local macher-agent-wire-backend gemini)
                  (let* ((all-chars (macher-agent-wire-total-chars chat-buf))
                         ;; Set :context-window so derived chars sit just below total-all and dedup avoids truncating Turn 1
                         (orig-cw (get 'gemini-3.1-pro-preview :context-window)))
                    (put 'gemini-3.1-pro-preview :context-window (/ (float (- all-chars 50)) 4000.0))
                    (unwind-protect
                        (progn
                          (goto-char (point-max))
                    (insert "follow up 3\n\n")
                    (goto-char (point-max))
                    (let* ((fsm-d1 (gptel-request nil :dry-run t :stream t
                                                  :transforms gptel-prompt-transform-functions))
                           (c-d1 (plist-get (plist-get (gptel-fsm-info fsm-d1) :data) :contents))
                           (t1-resp (plist-get (plist-get (aref (plist-get (aref c-d1 2) :parts) 0) :functionResponse) :response))
                           (t2-resp (plist-get (plist-get (aref (plist-get (aref c-d1 6) :parts) 0) :functionResponse) :response)))
                      (expect macher-agent-wire-dedup-turn-id :to-equal 2)
                      (expect macher-agent-wire-horizon-turn-id :to-be nil)
                      (expect (plist-get t1-resp :content) :to-match "duplicate")
                      (expect (plist-get t2-resp :content) :to-match "SENTINEL_DUP_TOOL_7788")
                      ;; Raw wbuf text remains immutable and glob search recalls the omitted tool output despite no truncation!
                      (expect (with-current-buffer wbuf (buffer-string)) :to-match "SENTINEL_DUP_TOOL_7788")
                      (expect (macher-agent-search-glob chat-buf "SENTINEL_DUP_TOOL_7788")
                              :to-match "SENTINEL_DUP_TOOL_7788")
                      ;; Next turn keeps the pinned dedup prefix byte-identical even though rem <= max-chars
                      (let ((fsm-d2 (gptel-request nil :dry-run t :stream t
                                                   :transforms gptel-prompt-transform-functions)))
                        (expect (plist-get (plist-get (gptel-fsm-info fsm-d2) :data) :contents)
                                :to-equal c-d1))))
                      (put 'gemini-3.1-pro-preview :context-window orig-cw))))

                ;; 3. Anthropic, OpenAI Chat, and OpenAI Responses ID correlation in deduplication
                (let ((macher-agent-max-duplicate-tools 1))
                  (let* ((b-anth (list (list :turn-id 1
                                             :entries (list (list :role "assistant"
                                                                  :content (vector (list :type "tool_use" :id "tu_1" :name "t" :input '(:a 1))))
                                                            (list :role "user"
                                                                  :content (vector (list :type "tool_result" :tool_use_id "tu_1" :content "OLD_ANTH"))))
                                             :chars 100)
                                       (list :turn-id 2
                                             :entries (list (list :role "assistant"
                                                                  :content (vector (list :type "tool_use" :id "tu_2" :name "t" :input '(:a 1))))
                                                            (list :role "user"
                                                                  :content (vector (list :type "tool_result" :tool_use_id "tu_2" :content "NEW_ANTH"))))
                                             :chars 100)))
                         (d-anth (macher-agent-wire-deduplicate-bundles b-anth 2)))
                    (expect (plist-get (aref (plist-get (nth 1 (plist-get (nth 0 d-anth) :entries)) :content) 0) :content)
                            :to-match "duplicate")
                    (expect (plist-get (aref (plist-get (nth 1 (plist-get (nth 1 d-anth) :entries)) :content) 0) :content)
                            :to-equal "NEW_ANTH")
                    ;; Original b-anth remained unmutated
                    (expect (plist-get (aref (plist-get (nth 1 (plist-get (nth 0 b-anth) :entries)) :content) 0) :content)
                            :to-equal "OLD_ANTH"))
                  (let* ((b-oai (list (list :turn-id 1
                                            :entries (list (list :role "assistant"
                                                                 :tool_calls (vector (list :id "c1" :function (list :name "t" :arguments "{\"b\":2,\"a\":1}"))))
                                                           (list :role "tool" :tool_call_id "c1" :content "OLD_OAI"))
                                            :chars 100)
                                      (list :turn-id 2
                                            :entries (list (list :role "assistant"
                                                                 :tool_calls (vector (list :id "c2" :function (list :name "t" :arguments "{\"a\":1,\"b\":2}"))))
                                                           (list :role "tool" :tool_call_id "c2" :content "NEW_OAI"))
                                            :chars 100)))
                         (d-oai (macher-agent-wire-deduplicate-bundles b-oai 2)))
                    (expect (plist-get (nth 1 (plist-get (nth 0 d-oai) :entries)) :content) :to-match "duplicate")
                    (expect (plist-get (nth 1 (plist-get (nth 1 d-oai) :entries)) :content) :to-equal "NEW_OAI"))
                  (let* ((b-resp (list (list :turn-id 1
                                             :entries (list (list :type "function_call" :call_id "r1" :name "t" :arguments "{\"a\":1}")
                                                            (list :type "function_call_output" :call_id "r1" :output "OLD_RESP"))
                                             :chars 100)
                                       (list :turn-id 2
                                             :entries (list (list :type "function_call" :call_id "r2" :name "t" :arguments "{\"a\":1}")
                                                            (list :type "function_call_output" :call_id "r2" :output "NEW_RESP"))
                                             :chars 100)))
                         (d-resp (macher-agent-wire-deduplicate-bundles b-resp 2)))
                    (expect (plist-get (nth 1 (plist-get (nth 0 d-resp) :entries)) :output) :to-match "duplicate")
                    (expect (plist-get (nth 1 (plist-get (nth 1 d-resp) :entries)) :output) :to-equal "NEW_RESP")))

                ;; 4. Equal-size adjacent spans summed accurately, silent hook invalidation, tagged gap horizon, and pre-pipeline backend switch
                (erase-buffer)
                (macher-agent-wire-clear-buffer chat-buf)
                (let ((wbuf (macher-agent-wire-buffer-for chat-buf t))
                      (msg-pos-before (with-current-buffer "*Messages*" (point-max))))
                  (with-current-buffer wbuf
                    (let ((inhibit-read-only t) (inhibit-modification-hooks t))
                      (let ((p1 (point)))
                        (insert "gap1\n\n")
                        (put-text-property p1 (point) 'macher-agent-span-id 1)
                        (put-text-property p1 (point) 'macher-agent-turn-id '(gap . 1))
                        (put-text-property p1 (point) 'macher-agent-wire-chars 123))
                      (let ((p2 (point)))
                        (insert "gap2\n\n")
                        (put-text-property p2 (point) 'macher-agent-span-id 2)
                        (put-text-property p2 (point) 'macher-agent-turn-id '(gap . 2))
                        (put-text-property p2 (point) 'macher-agent-wire-chars 123))))
                  ;; Adjacent equal-size spans must sum to 246, not coalesce to 123
                  (expect (macher-agent-wire-total-chars chat-buf) :to-equal 246)
                  ;; Tagged gap horizon stores (gap . span-id), never an integer offset
                  (let* ((gbundles (list (list :turn-id '(gap . 1) :entries '((:role "user" :content "g1")) :chars 123 :sbeg 1 :send 7)
                                         (list :turn-id '(gap . 2) :entries '((:role "user" :content "g2")) :chars 123 :sbeg 7 :send 13)
                                         (list :turn-id 1 :entries '((:role "user" :content "t1")) :chars 50 :sbeg 13 :send 20)))
                         (macher-agent-context-compaction-ratio 0.25)
                         (res-g (macher-agent-wire-resolve-horizon chat-buf gbundles 160)))
                    (expect macher-agent-wire-horizon-turn-id :to-equal '(gap . 2))
                    (expect (length (plist-get res-g :retained)) :to-equal 1))
                  ;; Clearing wire buffer fires macher-agent-wire-invalidated-hook cleanly without noise
                  (let* ((inv-args nil)
                         (macher-agent-wire-invalidated-hook
                          (list (lambda (buf reason) (setq inv-args (list buf reason))))))
                    (expect (plist-get (macher-agent-wire-horizon-bounds chat-buf 160) :wire-managed) :to-be t)
                    (macher-agent-wire-clear-buffer chat-buf)
                    (expect (macher-agent-wire-horizon-bounds chat-buf 160) :to-be nil)
                    (expect inv-args :to-equal (list chat-buf 'cleared))
                    (expect (with-current-buffer "*Messages*"
                              (buffer-substring-no-properties
                               (min (point-max) (max (point-min) msg-pos-before))
                               (point-max)))
                            :not :to-match "Zero-Mem graph and vector storage cleared"))
                  ;; Pre-pipeline local backend switch clears wbuf before Step 55
                  (setq-local macher-agent-wire-backend gemini)
                  (setq-local gptel-backend openai)
                  (setq-local gptel-model 'gpt-4o)
                  (insert "switch to openai\n\n")
                  (goto-char (point-max))
                  (gptel-request nil :dry-run t :stream nil
                                 :transforms gptel-prompt-transform-functions)
                  (expect (macher-agent-wire-has-spans-p chat-buf) :to-be nil))

                ;; 5. Intra-turn gap isolation, mid-span cursor protection, and untracked->skill backend switch
                (erase-buffer)
                (macher-agent-wire-clear-buffer chat-buf)
                (setq-local gptel-backend gemini)
                (setq-local gptel-model 'gemini-3.1-pro-preview)
                (let ((wbuf (macher-agent-wire-buffer-for chat-buf t))
                      (gptel--known-backends `(("WireGem07" . ,gemini) ("WireOAI07" . ,openai))))
                  ;; 5a. Intra-turn gap spans do not duplicate u-sp or prune enclosing turn on deletion
                  (insert "### user prompt ALPHA_U1\n")
                  (let ((u-beg (copy-marker 1 nil))
                        (u-end (copy-marker (point) nil))
                        (g1-beg (copy-marker (point) nil)))
                    (insert "intra gap one INTRA_G1\n")
                    (let ((g1-end (copy-marker (point) nil))
                          (f-beg (copy-marker (point) nil)))
                      (insert "final reply F1\n")
                      (put-text-property f-beg (point) 'gptel 'response)
                      (let ((f-end (copy-marker (point) nil)))
                        (with-current-buffer wbuf
                          (let ((inhibit-read-only t) (inhibit-modification-hooks t))
                            (goto-char (point-max))
                            (let ((p0 (point)))
                              (insert "### user prompt ALPHA_U1\n\n")
                              (macher-agent-wire-annotate-shadow-span
                               wbuf p0 (point)
                               (list 'macher-agent-turn-id 1 'macher-agent-span-kind 'user-prompt
                                     'macher-agent-wire-entries '((:role "user" :parts [(:text "user prompt ALPHA_U1")]))
                                     'macher-agent-wire-backend-type 'gptel-gemini 'macher-agent-wire-chars 40
                                     'macher-agent-orig-beg u-beg 'macher-agent-orig-end u-end
                                     'macher-agent-orig-nonempty t
                                     'macher-agent-norm-hash (macher-agent-wire-norm-hash chat-buf u-beg u-end))))
                            (let ((p1 (point)))
                              (insert "intra gap one INTRA_G1\n\n")
                              (macher-agent-wire-annotate-shadow-span
                               wbuf p1 (point)
                               (list 'macher-agent-turn-id 1 'macher-agent-span-kind 'gap
                                     'macher-agent-wire-entries '((:role "user" :parts [(:text "intra gap one INTRA_G1")]))
                                     'macher-agent-wire-backend-type 'gptel-gemini 'macher-agent-wire-chars 40
                                     'macher-agent-orig-beg g1-beg 'macher-agent-orig-end g1-end
                                     'macher-agent-orig-nonempty t
                                     'macher-agent-norm-hash (macher-agent-wire-norm-hash chat-buf g1-beg g1-end))))
                            (let ((p2 (point)))
                              (insert "final reply F1\n\n")
                              (put-text-property p2 (point) 'gptel 'response)
                              (macher-agent-wire-annotate-shadow-span
                               wbuf p2 (point)
                               (list 'macher-agent-turn-id 1 'macher-agent-span-kind 'model-final
                                     'macher-agent-wire-entries '((:role "model" :parts [(:text "final reply F1")]))
                                     'macher-agent-wire-backend-type 'gptel-gemini 'macher-agent-wire-chars 30
                                     'macher-agent-orig-beg f-beg 'macher-agent-orig-end f-end
                                     'macher-agent-orig-nonempty t
                                     'macher-agent-norm-hash (macher-agent-wire-norm-hash chat-buf f-beg f-end))))))
                        ;; Syncing twice must NOT duplicate u-sp or insert extra spans
                        (macher-agent-wire-sync-spans chat-buf (point-max) gemini)
                        (macher-agent-wire-sync-spans chat-buf (point-max) gemini)
                        (expect (length (macher-agent-wire-collect-spans wbuf)) :to-equal 3)
                        ;; Mid-span cursor send inside u-sp must NOT overwrite u-sp with truncated prefix
                        (let ((orig-u-hash (plist-get (car (macher-agent-wire-collect-spans wbuf)) :norm-hash)))
                          (macher-agent-wire-sync-spans chat-buf (+ (marker-position u-beg) 8) gemini)
                          (expect (plist-get (car (macher-agent-wire-collect-spans wbuf)) :norm-hash)
                                  :to-equal orig-u-hash))
                        ;; Deleting intra-turn gap INTRA_G1 prunes ONLY the gap span while keeping u-sp and f-sp
                        (delete-region (marker-position g1-beg) (marker-position g1-end))
                        (macher-agent-wire-sync-spans chat-buf (point-max) gemini)
                        (let ((rem-spans (macher-agent-wire-collect-spans wbuf)))
                          (expect (length rem-spans) :to-equal 2)
                          (expect (mapcar (lambda (s) (plist-get s :kind)) rem-spans)
                                  :to-equal '(user-prompt model-final))))))
                  ;; 5b. Untracked pre-history + skill backend switch rebuilds gap span under new skill backend
                  (erase-buffer)
                  (macher-agent-wire-clear-buffer chat-buf)
                  (setf (alist-get 'wir-oai-skill gptel--known-presets)
                        '(:system "OAI skill" :backend "WireOAI07" :model gpt-4o))
                  (insert "Prior untracked history.\n")
                  (let ((sp (point)))
                    (insert "\n")
                    (add-text-properties sp (point) '(gptel ignore rear-nonsticky (gptel))))
                  (insert "### @wir-oai-skill switch now\n\n")
                  (cl-letf (((symbol-function 'gptel-curl-get-response) #'ignore)
                            ((symbol-function 'gptel--url-get-response) #'ignore))
                    (goto-char (point-max))
                    (gptel-request nil :stream nil :transforms gptel-prompt-transform-functions)
                    (expect macher-agent-wire-backend :to-be openai)
                    (let ((g-sp (car (macher-agent-wire-collect-spans wbuf))))
                      (expect (plist-get g-sp :kind) :to-equal 'gap)
                      (expect (plist-get g-sp :backend-type) :to-equal 'gptel-openai))))))
          (when (buffer-live-p chat-buf) (kill-buffer chat-buf))
          (set-default 'gptel--known-presets orig-presets)
          (set-default 'gptel--known-tools orig-tools)))))

  ;; --------------------------------------------------------------------------
  ;; WIR-08: macher-agent-wire-rebuild-prompts preserves horizon max-chars & tool parts
  ;; --------------------------------------------------------------------------
  (it "WIR-08: rebuild-prompts preserves horizon truncation (max-chars) and Gemini tool parts"
    (let* ((gemini (gptel-make-gemini "WireRebuildGem08"
                                      :models '(gemini-3.1-pro-preview)
                                      :stream t))
           (chat-buf (generate-new-buffer "*wir-08-rebuild*")))
      (unwind-protect
          (with-current-buffer chat-buf
            (text-mode)
            (gptel-mode 1)
            (setq-local gptel-backend gemini)
            (setq-local gptel-model 'gemini-3.1-pro-preview)
            (setq-local macher-agent-wire-backend gemini)
            (let ((wbuf (macher-agent-wire-buffer-for chat-buf t))
                  (orig-cw (get 'gemini-3.1-pro-preview :context-window))
                  (macher-agent-context-compaction-ratio 0.25))
              (put 'gemini-3.1-pro-preview :context-window 0.045)
              (unwind-protect
                  (progn
              (cl-flet ((add-span (text turn-id kind entries chars response-p &optional shadow-text)
                          (let ((obeg (copy-marker (point) nil))
                                (nonempty (not (string-empty-p text))))
                            (when nonempty
                              (insert text)
                              (when response-p
                                (put-text-property obeg (point) 'gptel 'response)))
                            (let ((oend (copy-marker (point) nil))
                                  (nhash (if nonempty
                                             (macher-agent-wire-norm-hash chat-buf obeg (point))
                                           (sxhash-equal "")))
                                  (wtext (or shadow-text text)))
                              (with-current-buffer wbuf
                                (let ((inhibit-read-only t)
                                      (inhibit-modification-hooks t))
                                  (goto-char (point-max))
                                  (let ((wbeg (point)))
                                    (insert wtext)
                                    (when response-p
                                      (put-text-property wbeg (point) 'gptel 'response))
                                    (macher-agent-wire-annotate-shadow-span
                                     wbuf wbeg (point)
                                     (list 'macher-agent-turn-id turn-id
                                           'macher-agent-span-kind kind
                                           'macher-agent-wire-entries entries
                                           'macher-agent-wire-backend-type 'gptel-gemini
                                           'macher-agent-wire-chars chars
                                           'macher-agent-orig-beg obeg
                                           'macher-agent-orig-end oend
                                           'macher-agent-orig-nonempty nonempty
                                           'macher-agent-norm-hash nhash)))))))))
                (add-span "### OLD_TURN_1_ALPHA\n\n" 1 'user-prompt
                          '((:role "user" :parts [(:text "OLD_TURN_1_ALPHA")])) 100 nil)
                (add-span "OLD_REPLY_1\n\n" 1 'model-final
                          '((:role "model" :parts [(:text "OLD_REPLY_1")])) 100 t)
                (add-span "### OLD_TURN_2_BETA\n\n" 2 'user-prompt
                          '((:role "user" :parts [(:text "OLD_TURN_2_BETA")])) 100 nil)
                (add-span "OLD_REPLY_2\n\n" 2 'model-final
                          '((:role "model" :parts [(:text "OLD_REPLY_2")])) 100 t)
                (add-span "### RECENT_TURN_3_GAMMA\n\n" 3 'user-prompt
                          '((:role "user" :parts [(:text "RECENT_TURN_3_GAMMA")])) 40 nil)
                (add-span "" 3 'tool-step
                          '((:role "model"
                                   :parts [(:functionCall (:name "wire_read_tool" :args (:path "foo.el"))
                                                          :id "call_wir08_3")])
                            (:role "user"
                                   :parts [(:functionResponse (:name "wire_read_tool"
                                                               :id "call_wir08_3"
                                                               :response (:content "TOOL_BODY_3")))]))
                          40 nil
                          "``` tool (wire_read_tool)\nTOOL_BODY_3\n```\n\n")
                (add-span "RECENT_REPLY_3\n\n" 3 'model-final
                          '((:role "model" :parts [(:text "RECENT_REPLY_3")])) 40 t))
              (let ((cur-beg (point)))
                (insert "### CURRENT_PROMPT_DELTA\n")
                ;; Horizon truncates old turns, injects search_conversation_history alert, and retains Gemini tool parts
                (let* ((rebuilt (macher-agent-wire-rebuild-prompts
                                 chat-buf gemini nil
                                 (list :model 'gemini-3.1-pro-preview
                                       :macher-agent-prompt-bounds (cons cur-beg (point-max)))))
                       (printed (prin1-to-string rebuilt)))
                  (expect macher-agent-wire-horizon-turn-id :to-equal 2)
                  (expect printed :to-match "search_conversation_history")
                  (expect printed :not :to-match "OLD_TURN_1_ALPHA")
                  (expect printed :not :to-match "OLD_TURN_2_BETA")
                  (expect printed :to-match "RECENT_TURN_3_GAMMA")
                  (expect printed :to-match "CURRENT_PROMPT_DELTA")
                  (expect printed :to-match ":functionCall")
                  (expect printed :to-match ":functionResponse"))))
                (put 'gemini-3.1-pro-preview :context-window orig-cw))))
        (when (buffer-live-p chat-buf) (kill-buffer chat-buf)))))

  ;; --------------------------------------------------------------------------
  ;; WIR-09: macher-agent-wire-uninstall preserves custom hooks/protocol and re-install is idempotent
  ;; --------------------------------------------------------------------------
  (it "WIR-09: uninstall preserves custom hooks/protocol overrides and install is idempotent"
    (let ((custom-hijack (lambda (_fsm _buf) nil))
          (custom-transform (lambda (_fn _fsm) nil))
          (custom-hist-fn (lambda (_buf) 12345)))
      (unwind-protect
          (progn
            ;; Calling install repeatedly must be idempotent without duplicate hooks
            (macher-agent-wire-install)
            (macher-agent-wire-install)
            (expect (cl-count #'macher-agent-wire-finalize-transform gptel-prompt-transform-functions)
                    :to-equal 1)
            (expect (cl-count #'macher-agent-wire--on-fsm-hijack macher-agent-fsm-hijack-hook)
                    :to-equal 1)
            (expect (cl-count #'macher-agent-wire--on-pre-prompt-compile macher-agent-pre-prompt-compile-hook)
                    :to-equal 1)
            (expect (cl-count #'macher-agent-wire--on-prepare-prompt macher-agent-prepare-wire-prompt-hook)
                    :to-equal 1)
            (expect (cl-count #'macher-agent-wire--apply-prefix-to-fsm macher-agent-post-prompt-transform-hook)
                    :to-equal 1)
            (expect (cl-count #'macher-agent-wire-clone-buffer macher-agent-branch-chat-hook)
                    :to-equal 1)
            (expect (cl-count #'macher-agent-wire-clear-buffer macher-agent-backend-changed-hook)
                    :to-equal 1)

            ;; Register custom hooks and override one protocol variable before uninstall
            (add-hook 'macher-agent-fsm-hijack-hook custom-hijack)
            (add-hook 'gptel-prompt-transform-functions custom-transform)
            (setq macher-agent-history-chars-function custom-hist-fn)

            (macher-agent-wire-uninstall)

            ;; All wire hooks removed; custom hooks preserved
            (expect (memq #'macher-agent-wire-finalize-transform gptel-prompt-transform-functions) :to-be nil)
            (expect (memq #'macher-agent-wire--on-fsm-hijack macher-agent-fsm-hijack-hook) :to-be nil)
            (expect (memq #'macher-agent-wire--on-pre-prompt-compile macher-agent-pre-prompt-compile-hook) :to-be nil)
            (expect (memq #'macher-agent-wire--on-prepare-prompt macher-agent-prepare-wire-prompt-hook) :to-be nil)
            (expect (memq #'macher-agent-wire--apply-prefix-to-fsm macher-agent-post-prompt-transform-hook) :to-be nil)
            (expect (memq #'macher-agent-wire-clone-buffer macher-agent-branch-chat-hook) :to-be nil)
            (expect (memq #'macher-agent-wire-clear-buffer macher-agent-backend-changed-hook) :to-be nil)
            (expect (memq custom-hijack macher-agent-fsm-hijack-hook) :to-be-truthy)
            (expect (memq custom-transform gptel-prompt-transform-functions) :to-be-truthy)

            ;; Custom protocol override preserved; wire-owned protocol vars restored to defaults
            (expect macher-agent-history-chars-function :to-be custom-hist-fn)
            (expect macher-agent-conversation-source-buffer-function :to-be #'identity)
            (expect macher-agent-horizon-bounds-function :to-be nil)
            (expect macher-agent-has-prior-response-function :to-be nil)
            (expect macher-agent-last-committed-pos-function :to-be nil)
            (expect macher-agent-strip-wire-vars-function :to-be nil)
            (expect macher-agent-rebuild-prompts-function :to-be nil)

            ;; Re-install idempotently restores wire protocol and hooks while keeping custom hooks
            (macher-agent-wire-install)
            (macher-agent-wire-install)
            (expect macher-agent-history-chars-function :to-be #'macher-agent-wire-history-chars)
            (expect macher-agent-rebuild-prompts-function :to-be #'macher-agent-wire-rebuild-prompts)
            (expect (cl-count #'macher-agent-wire-finalize-transform gptel-prompt-transform-functions)
                    :to-equal 1)
            (expect (memq custom-hijack macher-agent-fsm-hijack-hook) :to-be-truthy)
            (expect (memq custom-transform gptel-prompt-transform-functions) :to-be-truthy)

            ;; Uninstalling when history-chars-function is wire-owned restores core default
            (macher-agent-wire-uninstall)
            (expect macher-agent-history-chars-function :to-be #'macher-agent-default-history-chars))
        (remove-hook 'macher-agent-fsm-hijack-hook custom-hijack)
        (remove-hook 'gptel-prompt-transform-functions custom-transform)
        (macher-agent-wire-install))))

  ;; --------------------------------------------------------------------------
  ;; WIR-10: Agent-driven inspect_context, drop_turns, drop_tool_steps, compact_turns
  ;; --------------------------------------------------------------------------
  (it "WIR-10: inspects, drops turns/tool-steps, compacts ranges, and enforces User->Assistant invariants"
    (with-temp-buffer
      (markdown-mode)
      (let* ((orig-buf (current-buffer))
             (backend (gptel-make-openai "WIR10-Mock" :stream nil :models '(mock-model)))
             (btype (type-of backend))
             (wbuf (macher-agent-wire-buffer-for orig-buf t))
             (invalidations nil)
             (inv-fn (lambda (_buf reason) (push reason invalidations))))
        (setq-local gptel-backend backend)
        (setq-local macher-agent-wire-backend backend)
        (setq-local macher-agent-wire-turn-counter 4)
        (cl-flet ((add-turn (tid u-txt tool-txt f-txt)
                    (let (ub ue tb te fb fe)
                      (with-current-buffer orig-buf
                        (goto-char (point-max))
                        (unless (= (point) (point-min)) (insert "\n\n"))
                        (setq ub (set-marker (make-marker) (point) orig-buf))
                        (insert "### " u-txt)
                        (setq ue (set-marker (make-marker) (point) orig-buf))
                        (insert "\n\n")
                        (when tool-txt
                          (setq tb (set-marker (make-marker) (point) orig-buf))
                          (insert tool-txt)
                          (setq te (set-marker (make-marker) (point) orig-buf))
                          (insert "\n\n"))
                        (when f-txt
                          (setq fb (set-marker (make-marker) (point) orig-buf))
                          (insert f-txt)
                          (put-text-property (marker-position fb) (point) 'gptel 'response)
                          (setq fe (set-marker (make-marker) (point) orig-buf))))
                      (let ((pos (with-current-buffer wbuf (point-max))))
                        (setq pos (macher-agent-wire--insert-synthetic-span
                                   wbuf pos (concat "### " u-txt) 'user-prompt tid
                                   (list (list :role "user" :content u-txt))
                                   btype orig-buf ub ue))
                        (when tool-txt
                          (setq pos (macher-agent-wire--insert-synthetic-span
                                     wbuf pos tool-txt 'tool-step tid
                                     (list (list :role "assistant" :content nil
                                                 :tool_calls [(:id "c1" :type "function" :function (:name "t" :arguments "{}"))])
                                           (list :role "tool" :tool_call_id "c1" :content tool-txt))
                                     btype orig-buf tb te)))
                        (when f-txt
                          (macher-agent-wire--insert-synthetic-span
                           wbuf pos f-txt 'model-final tid
                           (list (list :role "assistant" :content f-txt))
                           btype orig-buf fb fe))))))
          (unwind-protect
              (progn
                (add-hook 'macher-agent-wire-invalidated-hook inv-fn)
                (add-turn 1 "Remember ALPHA-111" nil "Noted ALPHA-111.")
                (add-turn 2 "Inspect files" "VERBOSE_TOOL_TRACE_PAYLOAD_XYZ" "Found 3 files.")
                (add-turn 3 "Remember BRAVO-222" nil "Noted BRAVO-222.")
                (add-turn 4 "Remember CHARLIE-333" nil "Noted CHARLIE-333.")

                ;; 1. inspect-context reports all 4 turns accurately
                (let ((report (macher-agent-wire-inspect-context orig-buf)))
                  (expect report :to-match "4 completed turns")
                  (expect report :to-match "Turn 1")
                  (expect report :to-match "Turn 2")
                  (expect report :to-match "ALPHA-111")
                  (expect report :to-match "prunable"))

                ;; 2. Guard rejects non-existent/active turn ID and tool-step drop on non-tool turn
                (expect (macher-agent-wire-stage-context-edit orig-buf '(99)) :to-throw 'error)
                (expect (macher-agent-wire-stage-context-edit orig-buf nil '(1)) :to-throw 'error)

                ;; 3. Drop turn 1 and drop tool-step of turn 2 (orig-buf stays display-only and untouched!)
                (let ((orig-before (buffer-substring-no-properties (point-min) (point-max)))
                      (msg (macher-agent-wire-stage-context-edit orig-buf '(1) '(2))))
                  (expect msg :to-match "SUCCESS: Scheduled context edit")
                  (macher-agent-wire-apply-pending-context-edits orig-buf)

                  (let ((live-text (buffer-substring-no-properties (point-min) (point-max)))
                        (wire-text (with-current-buffer wbuf (buffer-substring-no-properties (point-min) (point-max))))
                        (bundles (macher-agent-wire-build-turn-bundles wbuf orig-buf (point-max) backend)))
                    ;; orig-buf display text is completely preserved untouched
                    (expect live-text :to-equal orig-before)
                    ;; Shadow wire buffer & API bundles reflect the drops
                    (expect wire-text :not :to-match "ALPHA-111")
                    (expect wire-text :not :to-match "VERBOSE_TOOL_TRACE_PAYLOAD_XYZ")
                    (expect wire-text :to-match "Found 3 files")
                    (expect wire-text :to-match "BRAVO-222")
                    (expect wire-text :to-match "CHARLIE-333")
                    (expect (mapcar (lambda (b) (plist-get b :turn-id)) bundles) :to-equal '(2 3 4))
                    ;; Valid strict user -> assistant alternation across all surviving messages
                    (let ((roles (cl-loop for b in bundles
                                          append (mapcar (lambda (e) (plist-get e :role))
                                                         (plist-get b :entries)))))
                      (expect roles :to-equal '("user" "assistant" "user" "assistant" "user" "assistant")))
                    ;; sync-spans produces zero spurious gap spans and editing detached Turn 1 never resurrects it
                    (macher-agent-wire-sync-spans orig-buf (point-max) backend)
                    (expect (cl-remove-if-not (lambda (s) (eq (plist-get s :kind) 'gap))
                                              (macher-agent-wire-collect-spans wbuf))
                            :to-be nil)
                    (save-excursion
                      (goto-char (point-min))
                      (search-forward "ALPHA-111")
                      (insert " edited-in-display-only"))
                    (macher-agent-wire-sync-spans orig-buf (point-max) backend)
                    (expect (cl-remove-if-not (lambda (s) (eq (plist-get s :kind) 'gap))
                                              (macher-agent-wire-collect-spans wbuf))
                            :to-be nil)
                    (expect (memq 'context-edited invalidations) :to-be-truthy))

                  ;; 4. Compact turns 2..3 into a single User -> Assistant summary pair (wire-only)
                  (let ((before-compact (buffer-substring-no-properties (point-min) (point-max))))
                    (macher-agent-wire-stage-context-edit
                     orig-buf nil nil '(:from_turn 2 :to_turn 3 :summary "Distilled turns 2-3: 3 files and BRAVO-222."))
                    (macher-agent-wire-apply-pending-context-edits orig-buf)
                    (let* ((wire-text (with-current-buffer wbuf (buffer-substring-no-properties (point-min) (point-max))))
                           (bundles (macher-agent-wire-build-turn-bundles wbuf orig-buf (point-max) backend))
                           (roles (cl-loop for b in bundles
                                           append (mapcar (lambda (e) (plist-get e :role))
                                                          (plist-get b :entries)))))
                      (expect (buffer-substring-no-properties (point-min) (point-max))
                              :to-equal before-compact)
                      (expect (length bundles) :to-equal 2)
                      (expect roles :to-equal '("user" "assistant" "user" "assistant"))
                      (expect wire-text :to-match "Distilled turns 2-3")
                      (macher-agent-wire-sync-spans orig-buf (point-max) backend)
                      (expect (cl-remove-if-not (lambda (s) (eq (plist-get s :kind) 'gap))
                                                (macher-agent-wire-collect-spans wbuf))
                              :to-be nil)))))
            (remove-hook 'macher-agent-wire-invalidated-hook inv-fn)
            (macher-agent-wire-clear-buffer orig-buf))))))

  ;; --------------------------------------------------------------------------
  ;; WIR-11: Full context replacement (replace_all) replaces both orig-buf and wbuf
  ;; --------------------------------------------------------------------------
  (it "WIR-11: replaces all turns cleanly via replace_all in both orig-buf and wbuf with live anchored spans"
    (with-temp-buffer
      (markdown-mode)
      (let* ((orig-buf (current-buffer))
             (backend (gptel-make-openai "WIR11-Mock" :stream nil :models '(mock-model)))
             (btype (type-of backend))
             (wbuf (macher-agent-wire-buffer-for orig-buf t)))
        (setq-local gptel-backend backend)
        (setq-local macher-agent-wire-backend backend)
        (setq-local macher-agent-wire-turn-counter 2)
        (insert "### Old turn 1\n\nOld answer 1")
        (let ((u-beg (set-marker (make-marker) 1 orig-buf))
              (u-end (set-marker (make-marker) 15 orig-buf))
              (f-beg (set-marker (make-marker) 17 orig-buf))
              (f-end (set-marker (make-marker) 29 orig-buf)))
          (put-text-property 17 29 'gptel 'response)
          (let ((p (macher-agent-wire--insert-synthetic-span
                    wbuf (point-min) "### Old turn 1" 'user-prompt 1
                    '((:role "user" :content "Old turn 1")) btype orig-buf u-beg u-end)))
            (macher-agent-wire--insert-synthetic-span
             wbuf p "Old answer 1" 'model-final 1
             '((:role "assistant" :content "Old answer 1")) btype orig-buf f-beg f-end)))
        (unwind-protect
            (progn
              ;; Cannot combine replace_all with drop_turns
              (expect (macher-agent-wire-stage-context-edit orig-buf '(1) nil nil "Fresh summary")
                      :to-throw 'error)
              (let ((msg (macher-agent-wire-stage-context-edit
                          orig-buf nil nil nil "Clean working summary: DELTA-444.")))
                (expect msg :to-match "SUCCESS: Scheduled full context replacement"))
              (macher-agent-wire-apply-pending-context-edits orig-buf)
              (let* ((new-wbuf (macher-agent-wire-buffer-for orig-buf nil))
                     (live-text (buffer-substring-no-properties (point-min) (point-max)))
                     (wire-text (with-current-buffer new-wbuf
                                  (buffer-substring-no-properties (point-min) (point-max))))
                     (spans (macher-agent-wire-collect-spans new-wbuf))
                     (bundles (macher-agent-wire-build-turn-bundles new-wbuf orig-buf (point-max) backend))
                     (roles (cl-loop for b in bundles
                                     append (mapcar (lambda (e) (plist-get e :role))
                                                    (plist-get b :entries))))
                     (summary-pos (string-match "Clean working summary: DELTA-444\\." live-text))
                     (bounds (gptel--get-buffer-bounds)))
                ;; orig-buf is replaced with compacted context + ready prompt prefix
                (expect live-text
                        :to-equal "### [Compacted Context]\n\nClean working summary: DELTA-444.\n\n### ")
                (expect (point) :to-equal (point-max))
                ;; Summary carries gptel response + rear-nonsticky properties for save/restore
                (expect (get-text-property (1+ summary-pos) 'gptel) :to-equal 'response)
                (expect (get-text-property (1+ summary-pos) 'rear-nonsticky) :to-equal '(gptel))
                (expect (alist-get 'response bounds)
                        :to-equal (list (list (1+ summary-pos)
                                              (+ 1 summary-pos (length "Clean working summary: DELTA-444.")))))
                ;; wbuf holds anchored (non-detached) Turn 1 spans and zero detached ranges
                (expect macher-agent-wire--detached-ranges :to-be nil)
                (expect (length spans) :to-equal 2)
                (dolist (sp spans)
                  (expect (plist-get sp :detached) :to-be nil)
                  (expect (marker-buffer (plist-get sp :orig-beg)) :to-be orig-buf)
                  (expect (marker-buffer (plist-get sp :orig-end)) :to-be orig-buf))
                (expect wire-text :not :to-match "Old turn 1")
                (expect wire-text :to-match "Clean working summary: DELTA-444")
                (expect (length bundles) :to-equal 1)
                (expect roles :to-equal '("user" "assistant"))
                ;; sync-spans round-trips cleanly with no spurious gap spans
                (macher-agent-wire-sync-spans orig-buf (point-max) backend)
                (expect (cl-remove-if-not (lambda (s) (eq (plist-get s :kind) 'gap))
                                          (macher-agent-wire-collect-spans new-wbuf))
                        :to-be nil)
                (expect (length (macher-agent-wire-build-turn-bundles new-wbuf orig-buf (point-max) backend))
                        :to-equal 1)
                ;; User edits to the compacted summary in orig-buf propagate into wbuf on sync-spans
                (save-excursion
                  (goto-char (point-min))
                  (search-forward "DELTA-444")
                  (replace-match "DELTA-555" t t))
                (macher-agent-wire-sync-spans orig-buf (point-max) backend)
                (let ((updated-bundles (macher-agent-wire-build-turn-bundles new-wbuf orig-buf (point-max) backend)))
                  (expect (length updated-bundles) :to-equal 1)
                  (expect (prin1-to-string updated-bundles) :to-match "DELTA-555")
                  (expect (prin1-to-string updated-bundles) :not :to-match "DELTA-444"))))
          (macher-agent-wire-clear-buffer orig-buf)))))

  ;; --------------------------------------------------------------------------
  ;; WIR-12: Cache-friendly API-reported context usage signal suffix
  ;; --------------------------------------------------------------------------
  (it "WIR-12: formats ephemeral context usage signal from last API tokens and model :context-window"
    (with-temp-buffer
      (markdown-mode)
      (let* ((orig-buf (current-buffer))
             (test-model (make-symbol "wir12-model"))
             (unknown-model (make-symbol "wir12-unknown-model"))
             (backend (gptel-make-openai "WIR12-Mock" :stream nil :models (list test-model)))
             (wbuf (macher-agent-wire-buffer-for orig-buf t)))
        (put test-model :context-window 100) ; 100,000 tokens
        (setq-local gptel-backend backend)
        (setq-local gptel-model test-model)
        (insert "### Prompt\n\nAnswer")
        (let ((ub (set-marker (make-marker) 1 orig-buf))
              (ue (set-marker (make-marker) 11 orig-buf))
              (fb (set-marker (make-marker) 13 orig-buf))
              (fe (set-marker (make-marker) 19 orig-buf)))
          (let ((p (macher-agent-wire--insert-synthetic-span
                    wbuf (point-min) "### Prompt" 'user-prompt 1
                    (list (list :role "user" :content (make-string 300 ?a)))
                    (type-of backend) orig-buf ub ue)))
            (macher-agent-wire--insert-synthetic-span
             wbuf p "Answer" 'model-final 1
             (list (list :role "assistant" :content (make-string 300 ?b)))
             (type-of backend) orig-buf fb fe)))
        (unwind-protect
            (progn
              ;; Before any API feedback arrives
              (let ((macher-agent-wire-context-signal-threshold 0.0))
                (expect (macher-agent-wire--format-context-signal orig-buf)
                        :to-match "awaiting API token usage"))
              (let ((macher-agent-wire-context-signal-threshold 0.5))
                (expect (macher-agent-wire--format-context-signal orig-buf) :to-be nil))

              ;; Simulate cumulative gptel--token-usage (inflated across tool steps) vs last single API call
              (setq-local gptel--token-usage
                          (list (list :input 400000 :cached 400000 :output 20000)
                                (list :input 900000 :cached 900000 :output 50000)))
              (setq-local macher-agent-wire--last-api-tokens
                          (list :input 10000 :cached 45000 :output 5000)) ; 60,000 / 100,000 = 60%
              (let ((macher-agent-wire-context-signal-threshold 0.5))
                (let ((sig (macher-agent-wire--format-context-signal orig-buf)))
                  (expect sig :to-equal "[context: 60000/100000 tokens (60%), 1 turn, 0 chars in tool steps]")))
              (let ((macher-agent-wire-context-signal-threshold 0.9))
                (expect (macher-agent-wire--format-context-signal orig-buf) :to-be nil))
              ;; Model lacking :context-window reports raw API tokens without bogus percentage
              (let ((macher-agent-wire-context-signal-threshold 0.0))
                (expect (macher-agent-wire--format-context-signal orig-buf unknown-model)
                        :to-equal "[context: 60000 tokens (window unknown), 1 turn, 0 chars in tool steps]"))
              ;; inspect_context surfaces API token breakdown alongside wire char totals
              (let ((report (macher-agent-wire-inspect-context orig-buf)))
                (expect report :to-match (regexp-quote "60000/100000 tokens (60%; last API: 10000 input + 45000 cached + 5000 output)")))
              ;; orig-buf untouched
              (expect (buffer-substring-no-properties (point-min) (point-max))
                      :to-equal "### Prompt\n\nAnswer"))
          (macher-agent-wire-clear-buffer orig-buf)))))

  ;; --------------------------------------------------------------------------
  ;; WIR-13: Reasoning-only / empty model-final entries receive visible fallback
  ;; --------------------------------------------------------------------------
  (it "WIR-13: preserves thought blocks and thoughtSignature while ensuring non-empty visible output on reasoning-only replies"
    (let* ((gemini-entry
            (list :role "model"
                  :parts (vector (list :text "Internal plan" :thought t)
                                 (list :text "" :thoughtSignature "SIG-EMPTY-1"))))
           (gemini-with-text
            (list :role "model"
                  :parts (vector (list :text "Internal plan" :thought t)
                                 (list :text "Visible reply"))))
           (anthropic-entry
            (list :role "assistant"
                  :content (vector (list :type "thinking" :thinking "Deep thought")))))
      (expect (macher-agent-wire--entry-has-visible-output-p gemini-entry) :to-be nil)
      (expect (macher-agent-wire--entry-has-visible-output-p gemini-with-text) :to-be-truthy)
      (expect (macher-agent-wire--entry-has-visible-output-p anthropic-entry) :to-be nil)
      (let* ((patched-g (macher-agent-wire--ensure-entry-visible-text
                         gemini-entry "[No visible response]"))
             (g-parts (append (plist-get patched-g :parts) nil))
             (patched-a (macher-agent-wire--ensure-entry-visible-text
                         anthropic-entry "[No visible response]"))
             (a-blocks (append (plist-get patched-a :content) nil)))
        (expect (macher-agent-wire--entry-has-visible-output-p patched-g) :to-be-truthy)
        (expect (length g-parts) :to-equal 2)
        (expect (plist-get (nth 0 g-parts) :thought) :to-be t)
        (expect (plist-get (nth 1 g-parts) :text) :to-equal "[No visible response]")
        (expect (plist-get (nth 1 g-parts) :thoughtSignature) :to-equal "SIG-EMPTY-1")
        (expect (macher-agent-wire--entry-has-visible-output-p patched-a) :to-be-truthy)
        (expect (length a-blocks) :to-equal 2)
        (expect (plist-get (nth 1 a-blocks) :text) :to-equal "[No visible response]"))))

  ;; --------------------------------------------------------------------------
  ;; WIR-14: drop_current_tool_steps prunes active turn tool trace on DONE
  ;; --------------------------------------------------------------------------
  (it "WIR-14: prunes current turn tool-step span on DONE alone and combined with drop_turns"
    (with-temp-buffer
      (markdown-mode)
      (let* ((orig-buf (current-buffer))
             (backend (gptel-make-openai "WIR14-Mock" :stream nil :models '(mock-model)))
             (btype (type-of backend))
             (wbuf (macher-agent-wire-buffer-for orig-buf t)))
        (setq-local gptel-backend backend)
        (setq-local macher-agent-wire-backend backend)
        (setq-local macher-agent-wire-turn-counter 1)
        (cl-flet ((add-turn (tid u-txt tool-txt f-txt)
                    (let (ub ue tb te fb fe)
                      (with-current-buffer orig-buf
                        (goto-char (point-max))
                        (unless (= (point) (point-min)) (insert "\n\n"))
                        (setq ub (set-marker (make-marker) (point) orig-buf))
                        (insert "### " u-txt)
                        (setq ue (set-marker (make-marker) (point) orig-buf))
                        (insert "\n\n")
                        (when tool-txt
                          (setq tb (set-marker (make-marker) (point) orig-buf))
                          (insert tool-txt)
                          (setq te (set-marker (make-marker) (point) orig-buf))
                          (insert "\n\n"))
                        (when f-txt
                          (setq fb (set-marker (make-marker) (point) orig-buf))
                          (insert f-txt)
                          (put-text-property (marker-position fb) (point) 'gptel 'response)
                          (setq fe (set-marker (make-marker) (point) orig-buf))))
                      (let ((pos (with-current-buffer wbuf (point-max))))
                        (setq pos (macher-agent-wire--insert-synthetic-span
                                   wbuf pos (concat "### " u-txt) 'user-prompt tid
                                   (list (list :role "user" :content u-txt))
                                   btype orig-buf ub ue))
                        (when tool-txt
                          (setq pos (macher-agent-wire--insert-synthetic-span
                                     wbuf pos tool-txt 'tool-step tid
                                     (list (list :role "assistant" :content nil
                                                 :tool_calls [(:id "c1" :type "function" :function (:name "t" :arguments "{}"))])
                                           (list :role "tool" :tool_call_id "c1" :content tool-txt))
                                     btype orig-buf tb te)))
                        (when f-txt
                          (macher-agent-wire--insert-synthetic-span
                           wbuf pos f-txt 'model-final tid
                           (list (list :role "assistant" :content f-txt))
                           btype orig-buf fb fe))))))
          (unwind-protect
              (progn
                (add-turn 1 "Old noisy turn" nil "Old reply")
                ;; Cannot combine replace_all with drop_current_tool_steps
                (expect (macher-agent-wire-stage-context-edit orig-buf nil nil nil "Summary" t)
                        :to-throw 'error)
                ;; Stage drop_turns=(1) + drop_current_tool_steps=t while turn 2 is active
                (let ((msg (macher-agent-wire-stage-context-edit orig-buf '(1) nil nil nil t)))
                  (expect msg :to-match "drop_current_tool_steps=t"))
                ;; Simulate turn 2 completing in capture-done before finalize-done commits edits
                (setq-local macher-agent-wire-turn-counter 2)
                (add-turn 2 "Clean up context" "HUGE_CURRENT_TOOL_TRACE" "Cleanup complete.")
                (let ((orig-before (buffer-substring-no-properties (point-min) (point-max))))
                  (macher-agent-wire-apply-pending-context-edits orig-buf 2)
                  (let* ((live-text (buffer-substring-no-properties (point-min) (point-max)))
                         (wire-text (with-current-buffer wbuf (buffer-substring-no-properties (point-min) (point-max))))
                         (bundles (macher-agent-wire-build-turn-bundles wbuf orig-buf (point-max) backend))
                         (roles (cl-loop for b in bundles
                                         append (mapcar (lambda (e) (plist-get e :role))
                                                        (plist-get b :entries)))))
                    (expect live-text :to-equal orig-before)
                    (expect wire-text :not :to-match "Old noisy turn")
                    (expect wire-text :not :to-match "HUGE_CURRENT_TOOL_TRACE")
                    (expect wire-text :to-match "Cleanup complete.")
                    (expect (mapcar (lambda (b) (plist-get b :turn-id)) bundles) :to-equal '(2))
                    (expect roles :to-equal '("user" "assistant")))))
            (macher-agent-wire-clear-buffer orig-buf))))))
  ;; --------------------------------------------------------------------------
  ;; WIR-15: Gap-safe inspect_context and partial edit_context
  ;; --------------------------------------------------------------------------
  (it "WIR-15: tolerates untouched standalone gap spans, sweeps interleaved gaps in compact_turns, and drops gap IDs explicitly"
    (with-temp-buffer
      (markdown-mode)
      (let* ((orig-buf (current-buffer))
             (backend (gptel-make-openai "WIR15-Mock" :stream nil :models '(mock-model)))
             (btype (type-of backend))
             (wbuf (macher-agent-wire-buffer-for orig-buf t)))
        (setq-local gptel-backend backend)
        (setq-local macher-agent-wire-backend backend)
        (setq-local macher-agent-wire-turn-counter 3)
        (cl-flet ((add-turn (tid u-txt tool-txt f-txt)
                    (let (ub ue tb te fb fe)
                      (with-current-buffer orig-buf
                        (goto-char (point-max))
                        (unless (= (point) (point-min)) (insert "\n\n"))
                        (setq ub (set-marker (make-marker) (point) orig-buf))
                        (insert "### " u-txt)
                        (setq ue (set-marker (make-marker) (point) orig-buf))
                        (insert "\n\n")
                        (when tool-txt
                          (setq tb (set-marker (make-marker) (point) orig-buf))
                          (insert tool-txt)
                          (setq te (set-marker (make-marker) (point) orig-buf))
                          (insert "\n\n"))
                        (when f-txt
                          (setq fb (set-marker (make-marker) (point) orig-buf))
                          (insert f-txt)
                          (put-text-property (marker-position fb) (point) 'gptel 'response)
                          (setq fe (set-marker (make-marker) (point) orig-buf))))
                      (let ((pos (with-current-buffer wbuf (point-max))))
                        (setq pos (macher-agent-wire--insert-synthetic-span
                                   wbuf pos (concat "### " u-txt) 'user-prompt tid
                                   (list (list :role "user" :content u-txt))
                                   btype orig-buf ub ue))
                        (when tool-txt
                          (setq pos (macher-agent-wire--insert-synthetic-span
                                     wbuf pos tool-txt 'tool-step tid
                                     (list (list :role "assistant" :content nil
                                                 :tool_calls [(:id "c1" :type "function" :function (:name "t" :arguments "{}"))])
                                           (list :role "tool" :tool_call_id "c1" :content tool-txt))
                                     btype orig-buf tb te)))
                        (when f-txt
                          (macher-agent-wire--insert-synthetic-span
                           wbuf pos f-txt 'model-final tid
                           (list (list :role "assistant" :content f-txt))
                           btype orig-buf fb fe)))))
                  (add-gap (gap-txt)
                    (let (gb ge)
                      (with-current-buffer orig-buf
                        (goto-char (point-max))
                        (unless (= (point) (point-min)) (insert "\n\n"))
                        (setq gb (point))
                        (insert gap-txt)
                        (setq ge (point)))
                      (macher-agent-wire--insert-shadow-gap-span
                       wbuf orig-buf gb ge nil
                       (list (list :role "user" :content gap-txt))
                       nil 'gap btype))))
          (unwind-protect
              (progn
                (add-turn 1 "First prompt" nil "First reply.")
                (add-gap "STRAY_GAP_FRAGMENT_1")
                (add-turn 2 "Second prompt" "HUGE_TOOL_TRACE_2" "Second reply.")
                (add-gap "STRAY_GAP_FRAGMENT_2")
                (add-turn 3 "Third prompt" nil "Third reply.")

                (let* ((gap-spans (cl-remove-if-not (lambda (s) (eq (plist-get s :kind) 'gap))
                                                    (macher-agent-wire-collect-spans wbuf)))
                       (gap1-sid (plist-get (nth 0 gap-spans) :span-id))
                       (gap2-sid (plist-get (nth 1 gap-spans) :span-id))
                       (report (macher-agent-wire-inspect-context orig-buf)))
                  (expect (length gap-spans) :to-equal 2)
                  ;; inspect-context labels standalone gaps cleanly with preview text
                  (expect report :to-match (format "Gap gap:%d" gap1-sid))
                  (expect report :to-match "STRAY_GAP_FRAGMENT_1")
                  (expect report :not :to-match "Turn (gap \\.")

                  ;; 1. Partial drop_tool_steps + drop_current_tool_steps succeeds despite untouched gap spans
                  (let ((msg (macher-agent-wire-stage-context-edit orig-buf nil [2] nil nil t)))
                    (expect msg :to-match "SUCCESS: Scheduled context edit"))
                  (setq-local macher-agent-wire-turn-counter 4)
                  (add-turn 4 "Current turn" "HUGE_CURRENT_TOOL_4" "Current reply.")
                  (let ((orig-before (buffer-substring-no-properties (point-min) (point-max))))
                    (macher-agent-wire-apply-pending-context-edits orig-buf 4)
                    (let ((live-text (buffer-substring-no-properties (point-min) (point-max)))
                          (wire-text (with-current-buffer wbuf (buffer-substring-no-properties (point-min) (point-max)))))
                      (expect live-text :to-equal orig-before)
                      (expect wire-text :not :to-match "HUGE_TOOL_TRACE_2")
                      (expect wire-text :not :to-match "HUGE_CURRENT_TOOL_4")
                      (expect wire-text :to-match "Second reply.")
                      (expect wire-text :to-match "Current reply.")
                      (expect wire-text :to-match "STRAY_GAP_FRAGMENT_1"))

                    ;; 2. compact_turns 2..3 automatically sweeps interleaved gap2 into summary
                    (macher-agent-wire-stage-context-edit
                     orig-buf nil nil '(:from_turn 2 :to_turn 3 :summary "Compacted turns 2-3 including gap2."))
                    (macher-agent-wire-apply-pending-context-edits orig-buf)
                    (let ((live-text (buffer-substring-no-properties (point-min) (point-max)))
                          (wire-text (with-current-buffer wbuf (buffer-substring-no-properties (point-min) (point-max))))
                          (rem-gaps (cl-remove-if-not (lambda (s) (eq (plist-get s :kind) 'gap))
                                                      (macher-agent-wire-collect-spans wbuf))))
                      (expect live-text :to-equal orig-before)
                      (expect wire-text :not :to-match "STRAY_GAP_FRAGMENT_2")
                      (expect wire-text :to-match "Compacted turns 2-3 including gap2.")
                      (expect (length rem-gaps) :to-equal 1)
                      (expect (plist-get (car rem-gaps) :span-id) :to-equal gap1-sid))

                    ;; 3. Explicit drop_turns with string gap ID removes gap1 cleanly from wire only
                    (let ((msg (macher-agent-wire-stage-context-edit
                                orig-buf (vector (format "gap:%d" gap1-sid)))))
                      (expect msg :to-match "SUCCESS: Scheduled context edit"))
                    (macher-agent-wire-apply-pending-context-edits orig-buf)
                    (let* ((live-text (buffer-substring-no-properties (point-min) (point-max)))
                           (wire-text (with-current-buffer wbuf (buffer-substring-no-properties (point-min) (point-max))))
                           (bundles (macher-agent-wire-build-turn-bundles wbuf orig-buf (point-max) backend))
                           (roles (cl-loop for b in bundles
                                           append (mapcar (lambda (e) (plist-get e :role))
                                                          (plist-get b :entries)))))
                      (expect live-text :to-equal orig-before)
                      (expect wire-text :not :to-match "STRAY_GAP_FRAGMENT_1")
                      (expect (cl-remove-if-not (lambda (s) (eq (plist-get s :kind) 'gap))
                                                (macher-agent-wire-collect-spans wbuf))
                              :to-be nil)
                      (expect roles :to-equal '("user" "assistant" "user" "assistant" "user" "assistant"))
                      (macher-agent-wire-sync-spans orig-buf (point-max) backend)
                      (expect (cl-remove-if-not (lambda (s) (eq (plist-get s :kind) 'gap))
                                                (macher-agent-wire-collect-spans wbuf))
                              :to-be nil)))))
            (macher-agent-wire-clear-buffer orig-buf))))))

  ;; --------------------------------------------------------------------------
  ;; WIR-16: Partial-tool turns lacking model-final replaced with placeholder
  ;; --------------------------------------------------------------------------
  (it "WIR-16: prunes tool-step traces on turns without model-final by inserting a synthetic assistant placeholder"
    (with-temp-buffer
      (markdown-mode)
      (let* ((orig-buf (current-buffer))
             (backend (gptel-make-openai "WIR16-Mock" :stream nil :models '(mock-model)))
             (btype (type-of backend))
             (wbuf (macher-agent-wire-buffer-for orig-buf t)))
        (setq-local gptel-backend backend)
        (setq-local macher-agent-wire-backend backend)
        (setq-local macher-agent-wire-turn-counter 3)
        (cl-flet ((add-turn (tid u-txt tool-txt f-txt)
                    (let (ub ue tb te fb fe)
                      (with-current-buffer orig-buf
                        (goto-char (point-max))
                        (unless (= (point) (point-min)) (insert "\n\n"))
                        (when u-txt
                          (setq ub (set-marker (make-marker) (point) orig-buf))
                          (insert "### " u-txt)
                          (setq ue (set-marker (make-marker) (point) orig-buf))
                          (insert "\n\n"))
                        (when tool-txt
                          (setq tb (set-marker (make-marker) (point) orig-buf))
                          (insert tool-txt)
                          (setq te (set-marker (make-marker) (point) orig-buf))
                          (when f-txt (insert "\n\n")))
                        (when f-txt
                          (setq fb (set-marker (make-marker) (point) orig-buf))
                          (insert f-txt)
                          (put-text-property (marker-position fb) (point) 'gptel 'response)
                          (setq fe (set-marker (make-marker) (point) orig-buf))))
                      (let ((pos (with-current-buffer wbuf (point-max))))
                        (when u-txt
                          (setq pos (macher-agent-wire--insert-synthetic-span
                                     wbuf pos (concat "### " u-txt) 'user-prompt tid
                                     (list (list :role "user" :content u-txt))
                                     btype orig-buf ub ue)))
                        (when tool-txt
                          (setq pos (macher-agent-wire--insert-synthetic-span
                                     wbuf pos tool-txt 'tool-step tid
                                     (list (list :role "assistant" :content nil
                                                 :tool_calls [(:id "c1" :type "function" :function (:name "t" :arguments "{}"))])
                                           (list :role "tool" :tool_call_id "c1" :content tool-txt))
                                     btype orig-buf tb te)))
                        (when f-txt
                          (macher-agent-wire--insert-synthetic-span
                           wbuf pos f-txt 'model-final tid
                           (list (list :role "assistant" :content f-txt))
                           btype orig-buf fb fe))))))
          (unwind-protect
              (progn
                (add-turn 1 "Normal turn 1" nil "Reply 1.")
                ;; Partial-tool turn: user + tool-step, NO model-final
                (add-turn 2 "Truncated tool turn 2" "MASSIVE_PARTIAL_TOOL_TRACE_2" nil)
                ;; Orphaned tool-step only (no user, no final)
                (add-turn 3 nil "ORPHAN_TOOL_TRACE_3" nil)
                (add-turn 4 "Normal turn 4" nil "Reply 4.")

                ;; inspect-context marks Turn 2 and Turn 3 as prunable
                (let ((report (macher-agent-wire-inspect-context orig-buf)))
                  (expect report :to-match "Turn 2 .*prunable.*placeholder")
                  (expect report :to-match "Turn 3 .*orphaned tool-step"))

                ;; Prune Turn 2 (replace with placeholder), Turn 3 (drop orphan), and active Turn 5 (partial-tool)
                (let ((msg (macher-agent-wire-stage-context-edit orig-buf nil [2 3] nil nil t)))
                  (expect msg :to-match "SUCCESS: Scheduled context edit")
                  (expect msg :to-match "replace_tool_steps=(2)"))
                (setq-local macher-agent-wire-turn-counter 5)
                (add-turn 5 "Active partial turn 5" "ACTIVE_PARTIAL_TOOL_5" nil)
                (let ((orig-before (buffer-substring-no-properties (point-min) (point-max))))
                  (macher-agent-wire-apply-pending-context-edits orig-buf 5)

                  (let* ((live-text (buffer-substring-no-properties (point-min) (point-max)))
                         (wire-text (with-current-buffer wbuf (buffer-substring-no-properties (point-min) (point-max))))
                         (bundles (macher-agent-wire-build-turn-bundles wbuf orig-buf (point-max) backend))
                         (roles (cl-loop for b in bundles
                                         append (mapcar (lambda (e) (plist-get e :role))
                                                        (plist-get b :entries)))))
                    (expect live-text :to-equal orig-before)
                    (expect wire-text :not :to-match "MASSIVE_PARTIAL_TOOL_TRACE_2")
                    (expect wire-text :not :to-match "ORPHAN_TOOL_TRACE_3")
                    (expect wire-text :not :to-match "ACTIVE_PARTIAL_TOOL_5")
                    (expect wire-text :to-match "Truncated tool turn 2")
                    (expect wire-text :to-match "Active partial turn 5")
                    (expect wire-text :to-match "\\[Tool-step trace pruned\\]")
                    (expect (mapcar (lambda (b) (plist-get b :turn-id)) bundles) :to-equal '(1 2 4 5))
                    (expect roles :to-equal '("user" "assistant" "user" "assistant" "user" "assistant" "user" "assistant"))
                    ;; sync-spans produces zero spurious gaps
                    (macher-agent-wire-sync-spans orig-buf (point-max) backend)
                    (expect (cl-remove-if-not (lambda (s) (eq (plist-get s :kind) 'gap))
                                              (macher-agent-wire-collect-spans wbuf))
                            :to-be nil))))
            (macher-agent-wire-clear-buffer orig-buf))))))

  ;; --------------------------------------------------------------------------
  ;; WIR-17: Fuzzy parsing, best-effort mixed batches, and :json-false coercion
  ;; --------------------------------------------------------------------------
  (it "WIR-17: coerces falsy booleans, fuzzily parses turn IDs, skips invalid entries in mixed batches, and swaps reversed ranges"
    (with-temp-buffer
      (markdown-mode)
      (let* ((orig-buf (current-buffer))
             (backend (gptel-make-openai "WIR17-Mock" :stream nil :models '(mock-model)))
             (btype (type-of backend))
             (wbuf (macher-agent-wire-buffer-for orig-buf t)))
        (setq-local gptel-backend backend)
        (setq-local macher-agent-wire-backend backend)
        (setq-local macher-agent-wire-turn-counter 4)
        (cl-flet ((add-turn (tid u-txt tool-txt f-txt)
                    (let (ub ue tb te fb fe)
                      (with-current-buffer orig-buf
                        (goto-char (point-max))
                        (unless (= (point) (point-min)) (insert "\n\n"))
                        (setq ub (set-marker (make-marker) (point) orig-buf))
                        (insert "### " u-txt)
                        (setq ue (set-marker (make-marker) (point) orig-buf))
                        (insert "\n\n")
                        (when tool-txt
                          (setq tb (set-marker (make-marker) (point) orig-buf))
                          (insert tool-txt)
                          (setq te (set-marker (make-marker) (point) orig-buf))
                          (insert "\n\n"))
                        (when f-txt
                          (setq fb (set-marker (make-marker) (point) orig-buf))
                          (insert f-txt)
                          (put-text-property (marker-position fb) (point) 'gptel 'response)
                          (setq fe (set-marker (make-marker) (point) orig-buf))))
                      (let ((pos (with-current-buffer wbuf (point-max))))
                        (setq pos (macher-agent-wire--insert-synthetic-span
                                   wbuf pos (concat "### " u-txt) 'user-prompt tid
                                   (list (list :role "user" :content u-txt))
                                   btype orig-buf ub ue))
                        (when tool-txt
                          (setq pos (macher-agent-wire--insert-synthetic-span
                                     wbuf pos tool-txt 'tool-step tid
                                     (list (list :role "assistant" :content nil
                                                 :tool_calls [(:id "c1" :type "function" :function (:name "t" :arguments "{}"))])
                                           (list :role "tool" :tool_call_id "c1" :content tool-txt))
                                     btype orig-buf tb te)))
                        (when f-txt
                          (macher-agent-wire--insert-synthetic-span
                           wbuf pos f-txt 'model-final tid
                           (list (list :role "assistant" :content f-txt))
                           btype orig-buf fb fe))))))
          (unwind-protect
              (progn
                (add-turn 1 "Prompt 1" nil "Reply 1.")
                (add-turn 2 "Prompt 2" "TOOL_TRACE_2" "Reply 2.")
                (add-turn 3 "Prompt 3" nil "Reply 3.")
                (add-turn 4 "Prompt 4" "TOOL_TRACE_4" "Reply 4.")

                ;; 1. Boolean normalisation handles JSON false sentinels cleanly
                (expect (macher-agent-wire--normalize-bool :json-false) :to-be nil)
                (expect (macher-agent-wire--normalize-bool "false") :to-be nil)
                (expect (macher-agent-wire--normalize-bool 0) :to-be nil)
                (expect (macher-agent-wire--normalize-bool "") :to-be nil)
                (expect (macher-agent-wire--normalize-bool t) :to-be t)

                ;; 2. replace_all with empty vectors and :json-false succeeds (no false conflict)
                (let ((msg (macher-agent-wire-stage-context-edit orig-buf [] [] nil "Summary only" :json-false)))
                  (expect msg :to-match "SUCCESS: Scheduled full context replacement"))
                (setq-local macher-agent-wire--pending-context-edits nil)

                ;; 3. Zero-effective-edits still errors clearly
                (expect (macher-agent-wire-stage-context-edit orig-buf [99 "bogus"] [1] nil nil :json-false)
                        :to-throw 'error)

                ;; 4. Mixed fuzzy batch applies valid edits and skips invalid/overlapping ones
                (let ((msg (macher-agent-wire-stage-context-edit
                            orig-buf
                            ["Turn 1" 99 "bogus" 3]
                            [2.0 3 99]
                            '(:from_turn "4" :to_turn "3" :summary "Swapped range 3-4 summary.")
                            nil
                            :json-false)))
                  (expect msg :to-match "SUCCESS: Scheduled context edit")
                  (expect msg :to-match "drop_turns=(1)")
                  (expect msg :to-match "drop_tool_steps=(2)")
                  (expect msg :to-match "drop_current_tool_steps=nil")
                  (expect msg :to-match "compact=3..4")
                  (expect msg :to-match "Skipped:"))
                (let ((orig-before (buffer-substring-no-properties (point-min) (point-max))))
                  (macher-agent-wire-apply-pending-context-edits orig-buf 4)
                  (let* ((live-text (buffer-substring-no-properties (point-min) (point-max)))
                         (wire-text (with-current-buffer wbuf (buffer-substring-no-properties (point-min) (point-max))))
                         (bundles (macher-agent-wire-build-turn-bundles wbuf orig-buf (point-max) backend))
                         (roles (cl-loop for b in bundles
                                         append (mapcar (lambda (e) (plist-get e :role))
                                                        (plist-get b :entries)))))
                    (expect live-text :to-equal orig-before)
                    (expect wire-text :not :to-match "Prompt 1")
                    (expect wire-text :not :to-match "TOOL_TRACE_2")
                    (expect wire-text :to-match "Reply 2.")
                    (expect wire-text :to-match "Swapped range 3-4 summary.")
                    (expect (length bundles) :to-equal 2)
                    (expect roles :to-equal '("user" "assistant" "user" "assistant")))))
            (macher-agent-wire-clear-buffer orig-buf))))))

  ;; --------------------------------------------------------------------------
  ;; WIR-18: --prune-shadow-spans deduplicates duplicate span entries safely
  ;; --------------------------------------------------------------------------
  (it "WIR-18: deduplicates duplicate span-id entries in --prune-shadow-spans without deleting adjacent text"
    (with-temp-buffer
      (markdown-mode)
      (let* ((orig-buf (current-buffer))
             (backend (gptel-make-openai "WIR18-Mock" :stream nil :models '(mock-model)))
             (btype (type-of backend))
             (wbuf (macher-agent-wire-buffer-for orig-buf t)))
        (insert "### First\n\nSecond")
        (let ((ub1 (set-marker (make-marker) 1 orig-buf))
              (ue1 (set-marker (make-marker) 10 orig-buf))
              (ub2 (set-marker (make-marker) 12 orig-buf))
              (ue2 (set-marker (make-marker) 18 orig-buf)))
          (let ((p (macher-agent-wire--insert-synthetic-span
                    wbuf (point-min) "### First" 'user-prompt 1
                    '((:role "user" :content "First")) btype orig-buf ub1 ue1)))
            (macher-agent-wire--insert-synthetic-span
             wbuf p "Second" 'model-final 1
             '((:role "assistant" :content "Second")) btype orig-buf ub2 ue2)))
        (unwind-protect
            (let* ((spans (macher-agent-wire-collect-spans wbuf))
                   (sp1 (nth 0 spans))
                   (sp1-dup (copy-sequence sp1)))
              ;; Pass two copies of sp1 referencing the same :span-id
              (macher-agent-wire--prune-shadow-spans wbuf (list sp1 sp1-dup) orig-buf)
              (let ((rem (macher-agent-wire-collect-spans wbuf))
                    (wire-text (with-current-buffer wbuf (buffer-substring-no-properties (point-min) (point-max)))))
                (expect (length rem) :to-equal 1)
                (expect wire-text :to-match "Second")))
          (macher-agent-wire-clear-buffer orig-buf)))))

  ;; --------------------------------------------------------------------------
  ;; WIR-19: Adjacent replace-tool-step + compact_turns and detached markers
  ;; --------------------------------------------------------------------------
  (it "WIR-19: keeps markers intact on adjacent replace-tool-step + compact_turns and tolerates detached markers"
    ;; (a) Adjacent replace-tool-step on Turn 2 touching Turn 3 start + compact_turns 3..4
    (with-temp-buffer
      (markdown-mode)
      (let* ((orig-buf (current-buffer))
             (backend (gptel-make-openai "WIR19a-Mock" :stream nil :models '(mock-model)))
             (btype (type-of backend))
             (wbuf (macher-agent-wire-buffer-for orig-buf t))
             (te2 nil)
             (ub3 nil))
        (setq-local gptel-backend backend)
        (setq-local macher-agent-wire-backend backend)
        (setq-local macher-agent-wire-turn-counter 4)
        (cl-flet ((add-turn (tid u-txt tool-txt f-txt no-leading-sep)
                    (let (ub ue tb te fb fe)
                      (with-current-buffer orig-buf
                        (goto-char (point-max))
                        (unless (or (= (point) (point-min)) no-leading-sep)
                          (insert "\n\n"))
                        (setq ub (set-marker (make-marker) (point) orig-buf))
                        (insert "### " u-txt)
                        (setq ue (set-marker (make-marker) (point) orig-buf))
                        (insert "\n\n")
                        (when tool-txt
                          (setq tb (set-marker (make-marker) (point) orig-buf))
                          (insert tool-txt)
                          (setq te (set-marker (make-marker) (point) orig-buf))
                          (when f-txt (insert "\n\n")))
                        (when f-txt
                          (setq fb (set-marker (make-marker) (point) orig-buf))
                          (insert f-txt)
                          (put-text-property (marker-position fb) (point) 'gptel 'response)
                          (setq fe (set-marker (make-marker) (point) orig-buf))))
                      (when (= tid 2) (setq te2 te))
                      (when (= tid 3) (setq ub3 ub))
                      (let ((pos (with-current-buffer wbuf (point-max))))
                        (setq pos (macher-agent-wire--insert-synthetic-span
                                   wbuf pos (concat "### " u-txt) 'user-prompt tid
                                   (list (list :role "user" :content u-txt))
                                   btype orig-buf ub ue))
                        (when tool-txt
                          (setq pos (macher-agent-wire--insert-synthetic-span
                                     wbuf pos tool-txt 'tool-step tid
                                     (list (list :role "assistant" :content nil
                                                 :tool_calls [(:id "c1" :type "function" :function (:name "t" :arguments "{}"))])
                                           (list :role "tool" :tool_call_id "c1" :content tool-txt))
                                     btype orig-buf tb te)))
                        (when f-txt
                          (macher-agent-wire--insert-synthetic-span
                           wbuf pos f-txt 'model-final tid
                           (list (list :role "assistant" :content f-txt))
                           btype orig-buf fb fe))))))
          (unwind-protect
              (progn
                (add-turn 1 "Prompt 1" nil "Reply 1." nil)
                (add-turn 2 "Prompt 2" "ADJACENT_TOOL_TRACE_2" nil nil)
                ;; Turn 3 starts immediately at Turn 2 tool-step's orig-end
                (add-turn 3 "Prompt 3" nil "Reply 3." t)
                (add-turn 4 "Prompt 4" nil "Reply 4 with extra text." nil)
                (expect (marker-position te2) :to-equal (marker-position ub3))

                ;; Combine replace-tool-step on Turn 2 and compact_turns on Turns 3..4
                (let ((msg (macher-agent-wire-stage-context-edit
                            orig-buf nil [2]
                            '(:from_turn 3 :to_turn 4 :summary "Compacted 3-4.")
                            nil nil)))
                  (expect msg :to-match "SUCCESS: Scheduled context edit")
                  (expect msg :to-match "replace_tool_steps=(2)")
                  (expect msg :to-match "compact=3..4"))
                (let ((orig-before (buffer-substring-no-properties (point-min) (point-max))))
                  (macher-agent-wire-apply-pending-context-edits orig-buf 4)

                  (let* ((live-text (buffer-substring-no-properties (point-min) (point-max)))
                         (wire-text (with-current-buffer wbuf (buffer-substring-no-properties (point-min) (point-max))))
                         (spans (macher-agent-wire-collect-spans wbuf))
                         (t2-f (cl-find-if (lambda (s)
                                             (and (equal (plist-get s :turn-id) 2)
                                                  (eq (plist-get s :kind) 'model-final)))
                                           spans))
                         (t3-u (cl-find-if (lambda (s)
                                             (and (equal (plist-get s :turn-id) 3)
                                                  (eq (plist-get s :kind) 'user-prompt)))
                                           spans))
                         (t3-f (cl-find-if (lambda (s)
                                             (and (equal (plist-get s :turn-id) 3)
                                                  (eq (plist-get s :kind) 'model-final)))
                                           spans))
                         (bundles (macher-agent-wire-build-turn-bundles wbuf orig-buf (point-max) backend))
                         (roles (cl-loop for b in bundles
                                         append (mapcar (lambda (e) (plist-get e :role))
                                                        (plist-get b :entries)))))
                    ;; orig-buf display text stays completely untouched
                    (expect live-text :to-equal orig-before)
                    ;; wbuf holds detached synthetic placeholder and compacted turns
                    (expect wire-text :not :to-match "ADJACENT_TOOL_TRACE_2")
                    (expect wire-text :not :to-match "Prompt 3")
                    (expect wire-text :not :to-match "Prompt 4")
                    (expect wire-text :to-match "\\[Tool-step trace pruned\\]")
                    (expect wire-text :to-match "Compacted 3-4\\.")
                    (expect t2-f :to-be-truthy)
                    (expect t3-u :to-be-truthy)
                    (expect t3-f :to-be-truthy)
                    (expect (plist-get t2-f :detached) :to-be t)
                    (expect (plist-get t3-u :detached) :to-be t)
                    (expect (plist-get t3-f :detached) :to-be t)
                    (expect (mapcar (lambda (b) (plist-get b :turn-id)) bundles) :to-equal '(1 2 3))
                    (expect roles :to-equal '("user" "assistant" "user" "assistant" "user" "assistant"))
                    ;; sync-spans must succeed with zero spurious gaps
                    (macher-agent-wire-sync-spans orig-buf (point-max) backend)
                    (expect (cl-remove-if-not (lambda (s) (eq (plist-get s :kind) 'gap))
                                              (macher-agent-wire-collect-spans wbuf))
                            :to-be nil))))
            (macher-agent-wire-clear-buffer orig-buf)))))

    ;; (b) replace-tool-step with detached/nil orig-beg/orig-end markers completes cleanly
    (with-temp-buffer
      (markdown-mode)
      (let* ((orig-buf (current-buffer))
             (backend (gptel-make-openai "WIR19b-Mock" :stream nil :models '(mock-model)))
             (btype (type-of backend))
             (wbuf (macher-agent-wire-buffer-for orig-buf t)))
        (setq-local gptel-backend backend)
        (setq-local macher-agent-wire-backend backend)
        (setq-local macher-agent-wire-turn-counter 1)
        (insert "### Detached tool turn")
        (let* ((ub (set-marker (make-marker) (point-min) orig-buf))
               (ue (set-marker (make-marker) (point-max) orig-buf))
               (detached-beg (make-marker))
               (detached-end (make-marker))
               (p (macher-agent-wire--insert-synthetic-span
                   wbuf (point-min) "### Detached tool turn" 'user-prompt 1
                   '((:role "user" :content "Detached tool turn"))
                   btype orig-buf ub ue)))
          ;; Insert tool-step span with detached markers (no buffer)
          (macher-agent-wire--insert-synthetic-span
           wbuf p "DETACHED_TOOL_TRACE" 'tool-step 1
           (list (list :role "assistant" :content nil
                       :tool_calls [(:id "c1" :type "function" :function (:name "t" :arguments "{}"))])
                 (list :role "tool" :tool_call_id "c1" :content "DETACHED_TOOL_TRACE"))
           btype orig-buf detached-beg detached-end)
          (unwind-protect
              (progn
                (let ((msg (macher-agent-wire-stage-context-edit orig-buf nil [1] nil nil nil)))
                  (expect msg :to-match "SUCCESS: Scheduled context edit")
                  (expect msg :to-match "replace_tool_steps=(1)"))
                ;; Must not signal wrong-type-argument when orig-beg/orig-end are nil/detached
                (expect (macher-agent-wire-apply-pending-context-edits orig-buf 1)
                        :not :to-throw)
                (let* ((spans (macher-agent-wire-collect-spans wbuf))
                       (f-sp (cl-find 'model-final spans :key (lambda (s) (plist-get s :kind)))))
                  (expect f-sp :to-be-truthy)
                  (expect (plist-get f-sp :orig-beg) :to-be nil)
                  (expect (plist-get f-sp :orig-end) :to-be nil)
                  (expect (plist-get f-sp :orig-nonempty) :to-be nil)
                  (expect (plist-get f-sp :norm-hash) :to-be nil)))
            (macher-agent-wire-clear-buffer orig-buf))))))

  (it "WIR-20: prunes multiple tool-step spans, replaces empty-text model-finals, tolerates orphaned partials and empty vector compact_turns"
    (with-temp-buffer
      (markdown-mode)
      (let* ((orig-buf (current-buffer))
             (backend (gptel-make-openai "WIR20-Mock" :stream nil :models '(mock-model)))
             (btype (type-of backend))
             (wbuf (macher-agent-wire-buffer-for orig-buf t)))
        (setq-local gptel-backend backend)
        (setq-local macher-agent-wire-backend backend)
        (setq-local macher-agent-wire-turn-counter 3)
        ;; Turn 1: user + two tool-step spans + normal model-final
        (insert "### Turn 1\n\nTOOL_1A\nTOOL_1B\n\nFinal 1.\n\n### Turn 2\n\nTOOL_2\n\n### Orphan\n\nORPHAN_TOOL\n\nOrphan final.")
        (let* ((m (lambda (b e)
                    (cons (set-marker (make-marker) b orig-buf)
                          (set-marker (make-marker) e orig-buf))))
               (pos (with-current-buffer wbuf (point-min))))
          (cl-flet ((find-range (s)
                      (with-current-buffer orig-buf
                        (goto-char (point-min))
                        (search-forward s)
                        (funcall m (match-beginning 0) (match-end 0)))))
            (let ((r (find-range "### Turn 1")))
              (setq pos (macher-agent-wire--insert-synthetic-span
                         wbuf pos "### Turn 1" 'user-prompt 1
                         '((:role "user" :content "Turn 1")) btype orig-buf (car r) (cdr r))))
            (let ((r (find-range "TOOL_1A")))
              (setq pos (macher-agent-wire--insert-synthetic-span
                         wbuf pos "TOOL_1A" 'tool-step 1
                         '((:role "assistant" :content nil) (:role "tool" :content "TOOL_1A"))
                         btype orig-buf (car r) (cdr r))))
            (let ((r (find-range "TOOL_1B")))
              (setq pos (macher-agent-wire--insert-synthetic-span
                         wbuf pos "TOOL_1B" 'tool-step 1
                         '((:role "assistant" :content nil) (:role "tool" :content "TOOL_1B"))
                         btype orig-buf (car r) (cdr r))))
            (let ((r (find-range "Final 1.")))
              (setq pos (macher-agent-wire--insert-synthetic-span
                         wbuf pos "Final 1." 'model-final 1
                         '((:role "assistant" :content "Final 1.")) btype orig-buf (car r) (cdr r))))
            ;; Turn 2: user + tool-step + empty Gemini-style model-final (:parts [(:text "")])
            (let ((r (find-range "### Turn 2")))
              (setq pos (macher-agent-wire--insert-synthetic-span
                         wbuf pos "### Turn 2" 'user-prompt 2
                         '((:role "user" :content "Turn 2")) btype orig-buf (car r) (cdr r))))
            (let ((r (find-range "TOOL_2")))
              (setq pos (macher-agent-wire--insert-synthetic-span
                         wbuf pos "TOOL_2" 'tool-step 2
                         '((:role "assistant" :content nil) (:role "tool" :content "TOOL_2"))
                         btype orig-buf (car r) (cdr r)))
              (setq pos (macher-agent-wire--insert-synthetic-span
                         wbuf pos "" 'model-final 2
                         (list (list :role "model" :parts (vector (list :text ""))))
                         btype orig-buf (cdr r) (cdr r))))
            ;; Turn 3: pre-existing orphaned tool-step + final without user-prompt
            (let ((r (find-range "ORPHAN_TOOL")))
              (setq pos (macher-agent-wire--insert-synthetic-span
                         wbuf pos "ORPHAN_TOOL" 'tool-step 3
                         '((:role "assistant" :content nil) (:role "tool" :content "ORPHAN_TOOL"))
                         btype orig-buf (car r) (cdr r))))
            (let ((r (find-range "Orphan final.")))
              (setq pos (macher-agent-wire--insert-synthetic-span
                         wbuf pos "Orphan final." 'model-final 3
                         '((:role "assistant" :content "Orphan final."))
                         btype orig-buf (car r) (cdr r)))))
          (unwind-protect
              (progn
                ;; Mix nil/:json-null in drop_tool_steps and empty vector [] for compact_turns
                (let ((msg (macher-agent-wire-stage-context-edit
                            orig-buf nil [1 nil :json-null 2 3] [] nil nil)))
                  (expect msg :to-match "SUCCESS: Scheduled context edit")
                  (expect msg :to-match "drop_tool_steps=(1 3)")
                  (expect msg :to-match "replace_tool_steps=(2)"))
                (let ((orig-before (buffer-substring-no-properties (point-min) (point-max))))
                  (macher-agent-wire-apply-pending-context-edits orig-buf 3)
                  (let* ((spans (macher-agent-wire-collect-spans wbuf))
                         (wire-text (with-current-buffer wbuf (buffer-substring-no-properties (point-min) (point-max))))
                         (tool-spans (cl-remove-if-not (lambda (s) (eq (plist-get s :kind) 'tool-step)) spans))
                         (t2-finals (cl-remove-if-not
                                     (lambda (s) (and (equal (plist-get s :turn-id) 2)
                                                      (eq (plist-get s :kind) 'model-final)))
                                     spans)))
                    (expect tool-spans :to-be nil)
                    (expect (length t2-finals) :to-equal 1)
                    (expect (macher-agent-wire--span-has-visible-text-p (car t2-finals)) :to-be-truthy)
                    (expect (buffer-substring-no-properties (point-min) (point-max))
                            :to-equal orig-before)
                    (expect wire-text
                            :not :to-match "TOOL_1A\\|TOOL_1B\\|TOOL_2\\|ORPHAN_TOOL")
                    (expect wire-text
                            :to-match "\\[Tool-step trace pruned\\]"))))
            (macher-agent-wire-clear-buffer orig-buf))))))

  ;; --------------------------------------------------------------------------
  ;; WIR-21: Wire package discovers compact command and edit_context replace_all ends at TRET -> DONE
  ;; --------------------------------------------------------------------------
  (it "WIR-21: discovers compact command using edit_context and routes replace_all TRET directly to DONE"
    (let ((macher-agent-plugin-skill-directories nil)
          (macher-agent-skill-directories nil)
          (macher-agent-install-hook nil)
          (gptel--known-tools nil)
          (gptel--known-presets nil)
          (gptel-directives nil)
          (macher-agent-global-skills-alist nil)
          (macher-agent-tools-registry nil)
          (wait-called nil))
      (unwind-protect
          (progn
            (macher-agent-wire-install)
            (macher-agent-initialize-skills)
            (let* ((compact-entry (assq 'compact macher-agent-global-skills-alist))
                   (compact-meta (cdr compact-entry))
                   (ctx-mgr-entry (assq 'context-manager macher-agent-global-skills-alist))
                   (edit-tool (gptel-get-tool "edit_context"))
                   (inspect-tool (gptel-get-tool "inspect_context")))
              (expect compact-entry :to-be-truthy)
              (expect (plist-get compact-meta :is-command) :to-be t)
              (expect (mapcar #'gptel-tool-name (plist-get compact-meta :tools)) :to-equal '("edit_context"))
              (expect ctx-mgr-entry :to-be-truthy)
              (expect edit-tool :to-be-truthy)
              (expect inspect-tool :to-be-truthy)
              (with-temp-buffer
                (markdown-mode)
                (insert "### Old turn\n\nOld long conversation text")
                (setq-local gptel-mode t)
                (setq-local gptel-post-response-functions nil)
                (let* ((buf (current-buffer))
                       (backend (gptel-make-openai "WIR17-Mock" :key "dummy" :models '(gpt-4o)))
                       (start-marker (copy-marker (point-max)))
                       (tool-call (list :name "edit_context"
                                        :args (list :replace_all "Compacted state summary")
                                        :id "call_1"))
                       (fsm (gptel-make-fsm
                             :state 'TOOL
                             :table gptel-send--transitions
                             :handlers gptel-send--handlers
                             :info (list :buffer buf
                                         :position start-marker
                                         :backend backend
                                         :model 'gpt-4o
                                         :tools (list edit-tool)
                                         :tool-use (list tool-call)
                                         :data (list :messages [(:role "user" :content "@compact")])
                                         :callback #'ignore))))
                  (setq-local gptel-backend backend)
                  (setq-local macher-agent-active-fsm fsm)
                  (setq-local macher-agent-wire--last-api-tokens '(:input 50000 :cached 20000 :output 2000))
                  (macher-agent-wire--on-fsm-hijack fsm buf)
                  (cl-letf (((symbol-function 'gptel--handle-wait)
                             (lambda (_f) (setq wait-called t)))
                            ((symbol-function 'gptel--update-status)
                             (lambda (&rest _) nil))
                            ((symbol-function 'gptel--update-token-usage)
                             (lambda (&rest _) nil))
                            ((symbol-function 'gptel-prompt-prefix-string)
                             (lambda () "### ")))
                    (gptel--handle-tool-use fsm)
                    (expect wait-called :to-be nil)
                    (expect (gptel-fsm-state fsm) :to-equal 'DONE)
                    ;; orig-buf is replaced with compacted summary + single ready prompt prefix
                    (expect (buffer-substring-no-properties (point-min) (point-max))
                            :to-equal "### [Compacted Context]\n\nCompacted state summary\n\n### ")
                    (expect (point) :to-equal (point-max))
                    (let* ((wbuf (macher-agent-wire-buffer-for buf nil))
                           (spans (macher-agent-wire-collect-spans wbuf)))
                      (expect (with-current-buffer wbuf (buffer-substring-no-properties (point-min) (point-max)))
                              :to-match "Compacted state summary")
                      (expect (length spans) :to-equal 2)
                      (dolist (sp spans)
                        (expect (plist-get sp :detached) :to-be nil)))
                    ;; replace_all clears stale pre-compaction API token cache
                    (expect macher-agent-wire--last-api-tokens :to-be nil)
                    (expect (macher-agent-wire-has-spans-p buf) :to-be-truthy))
                  (macher-agent-wire-clear-buffer buf)))))
        (macher-agent-wire-uninstall)
        (macher-agent-wire-install))))

  ;; --------------------------------------------------------------------------
  ;; WIR-22: API token capture lifecycle across TPRE, DONE, partial edit, and clone
  ;; --------------------------------------------------------------------------
  (it "WIR-22: captures single-call API tokens on TPRE/DONE, marks stale on partial edit, and copies on clone"
    (let ((orig-buf (generate-new-buffer "*wir18-orig*"))
          (child-buf (generate-new-buffer "*wir18-child*"))
          (test-model (make-symbol "wir18-model")))
      (put test-model :context-window 200) ; 200,000 tokens
      (unwind-protect
          (with-current-buffer orig-buf
            (markdown-mode)
            (let* ((backend (gptel-make-openai "WIR18-Mock" :stream nil :models (list test-model)))
                   (btype (type-of backend))
                   (wbuf (macher-agent-wire-buffer-for orig-buf t)))
              (setq-local gptel-backend backend)
              (setq-local gptel-model test-model)
              (setq-local macher-agent-wire-backend backend)
              (insert "### Turn 1\n\nTool output\n\nReply 1")
              (let ((ub (set-marker (make-marker) 1 orig-buf))
                    (ue (set-marker (make-marker) 11 orig-buf))
                    (tb (set-marker (make-marker) 13 orig-buf))
                    (te (set-marker (make-marker) 24 orig-buf))
                    (fb (set-marker (make-marker) 26 orig-buf))
                    (fe (set-marker (make-marker) 33 orig-buf)))
                (put-text-property 26 33 'gptel 'response)
                (let ((p (macher-agent-wire--insert-synthetic-span
                          wbuf (point-min) "### Turn 1" 'user-prompt 1
                          '((:role "user" :content "Turn 1")) btype orig-buf ub ue)))
                  (setq p (macher-agent-wire--insert-synthetic-span
                           wbuf p "Tool output" 'tool-step 1
                           '((:role "assistant" :content nil) (:role "tool" :content "Tool output"))
                           btype orig-buf tb te))
                  (macher-agent-wire--insert-synthetic-span
                   wbuf p "Reply 1" 'model-final 1
                   '((:role "assistant" :content "Reply 1")) btype orig-buf fb fe)))
              ;; 1. TPRE handler captures single-call :tokens without summing :tokens-full
              (let ((fsm (gptel-make-fsm
                          :state 'TPRE
                          :handlers (copy-alist gptel-send--handlers)
                          :info (list :buffer orig-buf
                                      :tokens '(:input 20000 :cached 60000 :output 2000)
                                      :tokens-full '(:input 180000 :cached 500000 :output 15000)
                                      :callback #'ignore))))
                (macher-agent-wire--on-fsm-hijack fsm orig-buf)
                (let ((tpre-fns (alist-get 'TPRE (gptel-fsm-handlers fsm))))
                  (expect (memq #'macher-agent-wire--record-api-tokens tpre-fns) :to-be-truthy))
                (macher-agent-wire--record-api-tokens fsm)
                (expect macher-agent-wire--last-api-tokens :to-equal '(:input 20000 :cached 60000 :output 2000))
                (expect macher-agent-wire--last-api-tokens-stale :to-be nil)
                (expect (macher-agent-wire--format-context-signal orig-buf)
                        :to-match "82000/200000 tokens (41%)"))
              ;; 2. Partial edit marks cached API token count as stale
              (macher-agent-wire-stage-context-edit orig-buf nil '(1) nil nil nil)
              (macher-agent-wire-apply-pending-context-edits orig-buf)
              (expect macher-agent-wire--last-api-tokens-stale :to-be t)
              (expect (macher-agent-wire--format-context-signal orig-buf)
                      :to-match "\[stale after edit\]")
              ;; 3. Branch cloning copies last API tokens and stale flag to child buffer
              (macher-agent-wire-clone-buffer orig-buf child-buf)
              (expect (buffer-local-value 'macher-agent-wire--last-api-tokens child-buf)
                      :to-equal '(:input 20000 :cached 60000 :output 2000))
              (expect (buffer-local-value 'macher-agent-wire--last-api-tokens-stale child-buf)
                      :to-be t)
              ;; 4. Next API response on DONE clears stale flag and updates count
              (let ((fsm2 (gptel-make-fsm
                           :state 'DONE
                           :info (list :buffer orig-buf
                                       :tokens '(:input 5000 :cached 35000 :output 1000)))))
                (macher-agent-wire--capture-done fsm2)
                (expect macher-agent-wire--last-api-tokens-stale :to-be nil)
                (expect (macher-agent-wire--format-context-signal orig-buf)
                        :to-match (regexp-quote "41000/200000 tokens (20%)")))))
        (when (buffer-live-p orig-buf)
          (macher-agent-wire-clear-buffer orig-buf)
          (kill-buffer orig-buf))
        (when (buffer-live-p child-buf)
          (macher-agent-wire-clear-buffer child-buf)
          (kill-buffer child-buf)))))

  ;; --------------------------------------------------------------------------
  ;; WIR-10
  ;; --------------------------------------------------------------------------
  (it "WIR-10: sanitises partial responses on ABRT/ERRS, closes unclosed fences, keeps rend-m locked, and preserves clean continuation"
    (macher-agent-test-with-git-workspace (_root ctx _owner-buf
                                                 '(("app.el" . "(defun app () t)\n")))
      (let* ((gptel--known-backends nil)
             (orig-presets (copy-alist (default-value 'gptel--known-presets)))
             (orig-tools (copy-tree (default-value 'gptel--known-tools)))
             (gemini (gptel-make-gemini "WireGem10" :models '(gemini-3.1-pro-preview) :stream t))
             (chat-buf (generate-new-buffer "*wir10-main*")))
        (unwind-protect
            (progn
              (with-current-buffer chat-buf
                (setq-local default-directory (macher-agent-context-project-root ctx))
                (markdown-mode)
                (gptel-mode 1)
                (macher-agent-mode 1)
                (setq-local gptel-backend gemini)
                (setq-local gptel-model 'gemini-3.1-pro-preview)
                (setq-local gptel-include-reasoning t)
                (setq-local macher-agent-persistent-context ctx)
                (setf (macher-agent-context-owner-buffer ctx) chat-buf)
                (setq-local gptel--known-presets
                            (cons (cons 'wir10-ro '(:description "Test read preset" :system "RO_MARKER"))
                                  (copy-alist gptel--known-presets)))

                ;; 1. Commit Turn 1 cleanly via DONE and verify rend-m stays insertion-type nil
                (insert "### First question")
                (goto-char (point-max))
                (let ((fsm1 (gptel-make-fsm :table (copy-alist gptel-send--transitions)
                                            :handlers (copy-alist gptel-send--handlers))))
                  (cl-letf (((symbol-function 'gptel-curl-get-response) #'ignore))
                    (gptel-request nil :stream t :transforms gptel-prompt-transform-functions :fsm fsm1)
                    (let* ((inf (gptel-fsm-info fsm1))
                           (cb (plist-get inf :callback)))
                      (funcall cb "First answer." inf)
                      (gptel--fsm-transition fsm1 'DONE))
                    (let* ((wbuf (macher-agent-wire-buffer-for chat-buf nil))
                           (spans (macher-agent-wire-collect-spans wbuf))
                           (f1 (cl-find 'model-final spans :key (lambda (s) (plist-get s :kind))))
                           (rend-m (plist-get f1 :orig-end)))
                      (expect (marker-insertion-type rend-m) :to-be nil)
                      ;; Response text carries rear-nonsticky (gptel) from post-response hook
                      (expect (get-text-property (1- (marker-position rend-m)) 'rear-nonsticky)
                              :to-equal '(gptel)))))

                ;; 2. Simulate Turn 2 streaming an unclosed reasoning block then hitting ABRT
                (goto-char (point-max))
                (insert "Second question")
                (let* ((wbuf (macher-agent-wire-buffer-for chat-buf nil))
                       (wsize-before (with-current-buffer wbuf (buffer-size)))
                       (fsm2 (gptel-make-fsm :table (copy-alist gptel-send--transitions)
                                             :handlers (copy-alist gptel-send--handlers))))
                  (cl-letf (((symbol-function 'gptel-curl-get-response) #'ignore))
                    (gptel-request nil :stream t :transforms gptel-prompt-transform-functions :fsm fsm2)
                    (let* ((inf (gptel-fsm-info fsm2))
                           (cb (plist-get inf :callback)))
                      (plist-put inf :reasoning-block 'in)
                      (funcall cb '(reasoning . "Partial thought without closing fence") inf)
                      (gptel--fsm-transition fsm2 'ABRT))
                    ;; Shadow buffer rolled back cleanly
                    (expect (with-current-buffer wbuf (buffer-size)) :to-equal wsize-before)
                    ;; Main buffer closed the reasoning fence, marked aborted range ignore + rear-nonsticky,
                    ;; and appended an unpropertised prompt prefix
                    (let ((txt (buffer-string)))
                      (expect txt :to-match "``` reasoning\nPartial thought without closing fence\n```")
                      (expect txt :to-match "###[ \t]*\\'"))
                    (save-excursion
                      (goto-char (point-min))
                      (search-forward "Partial thought")
                      (expect (get-text-property (match-beginning 0) 'gptel) :to-equal 'ignore)
                      (expect (get-text-property (match-beginning 0) 'front-sticky) :to-be nil)
                      (expect (memq 'gptel (get-text-property (match-beginning 0) 'rear-nonsticky)) :to-be-truthy)
                      (expect (get-text-property (match-beginning 0) 'macher-agent-aborted) :to-be t))
                    ;; Trailing prompt prefix is unpropertised
                    (expect (get-text-property (1- (point-max)) 'gptel) :to-be nil)))

                ;; 3. Continuing with @wir10-ro extracts the preset and produces valid User -> Model -> User payload
                (goto-char (point-max))
                (insert "@wir10-ro continue after abort")
                (let* ((fsm3 (gptel-request nil :dry-run t :stream t
                                            :transforms gptel-prompt-transform-functions))
                       (inf3 (gptel-fsm-info fsm3))
                       (contents (plist-get (plist-get inf3 :data) :contents))
                       (roles (mapcar (lambda (c) (plist-get c :role)) (append contents nil))))
                  (expect (plist-get inf3 :inline-skills) :to-equal '(wir10-ro))
                  (expect (plist-get inf3 :system) :to-match "RO_MARKER")
                  (expect roles :to-equal '("user" "model" "user")))

                ;; 4. ERRS before any streaming occurs must NOT insert a spurious prompt prefix
                (let* ((len-before (point-max))
                       (fsm4 (gptel-make-fsm :table (copy-alist gptel-send--transitions)
                                             :handlers (copy-alist gptel-send--handlers))))
                  (cl-letf (((symbol-function 'gptel-curl-get-response) #'ignore))
                    (goto-char (point-max))
                    (gptel-request nil :stream t :transforms gptel-prompt-transform-functions :fsm fsm4)
                    (plist-put (gptel-fsm-info fsm4) :error "HTTP 400 Bad Request")
                    (plist-put (gptel-fsm-info fsm4) :status "400")
                    (gptel--fsm-transition fsm4 'ERRS)
                    (expect (point-max) :to-equal len-before)))

                ;; 5. Deleting trailing prompt/aborted text back to Turn 1's rend-m and typing must NOT
                ;;    expand Turn 1's model-final span or paint gptel response on new user text
                (let* ((wbuf (macher-agent-wire-buffer-for chat-buf nil))
                       (spans (macher-agent-wire-collect-spans wbuf))
                       (f1 (cl-find 'model-final spans :key (lambda (s) (plist-get s :kind))))
                       (rend1 (marker-position (plist-get f1 :orig-end))))
                  (delete-region rend1 (point-max))
                  (goto-char (point-max))
                  (insert "\n\n### @wir10-ro retry cleanly")
                  (expect (marker-position (plist-get f1 :orig-end)) :to-equal rend1)
                  (let* ((fsm5 (gptel-request nil :dry-run t :stream t
                                              :transforms gptel-prompt-transform-functions))
                         (inf5 (gptel-fsm-info fsm5)))
                    (expect (plist-get inf5 :inline-skills) :to-equal '(wir10-ro))
                    (expect (get-text-property (1- (point-max)) 'gptel) :to-be nil)))))
          (when (buffer-live-p chat-buf)
            (macher-agent-wire-clear-buffer chat-buf)
            (kill-buffer chat-buf))
          (set-default 'gptel--known-presets orig-presets)
          (set-default 'gptel--known-tools orig-tools)))))


  ;; --------------------------------------------------------------------------
  ;; WIR-23: Edited prompt remnant (`### @skill ') does not swallow Turn 2 @skill
  ;; --------------------------------------------------------------------------
  (it "WIR-23: prunes Turn 1 edited down to prefix/@skill remnant so Turn 2 activates @skill without stale history"
    (macher-agent-test-with-git-workspace (_root _ctx chat-buf)
      (let* ((orig-presets (copy-alist (default-value 'gptel--known-presets)))
             (orig-tools (copy-tree (default-value 'gptel--known-tools)))
             (openai (gptel-make-openai "Wir23OpenAI" :models '(gpt-4o) :stream t))
             (plan-tool (gptel-make-tool :name "wir23_plan_tool" :description "Plan tool" :category "misc" :args nil :function #'ignore)))
        (unwind-protect
            (with-current-buffer chat-buf
              (markdown-mode)
              (gptel-mode 1)
              (macher-agent-mode 1)
              (setq-local gptel-backend openai)
              (setq-local gptel-model 'gpt-4o)
              (setq-local gptel-tools nil)
              (macher-agent-register-tool-in-gptel-tables plan-tool "misc")
              (setq-local gptel--known-presets
                          (cons (cons 'wir23-plan
                                      (list :system "Plan prompt"
                                            :tools '("wir23_plan_tool")))
                                (copy-alist gptel--known-presets)))
              (setq-local macher-agent-wire-backend openai)
              (let* ((wbuf (macher-agent-wire-buffer-for chat-buf t))
                     (u1-beg (progn (insert "### first spawn two sub-agents") (copy-marker (point-min) nil)))
                     (u1-end (copy-marker (point-max) nil))
                     (u1-hash (macher-agent-wire-norm-hash chat-buf u1-beg u1-end)))
                (with-current-buffer wbuf
                  (let ((inhibit-read-only t) (inhibit-modification-hooks t))
                    (erase-buffer)
                    (let ((sb (point)))
                      (insert "### first spawn two sub-agents\n\n")
                      (macher-agent-wire-annotate-shadow-span
                       wbuf sb (point)
                       (list 'macher-agent-turn-id 1
                             'macher-agent-span-kind 'user-prompt
                             'macher-agent-wire-entries '((:role "user" :content [(:type "text" :text "first spawn two sub-agents")]))
                             'macher-agent-wire-backend-type 'gptel-openai
                             'macher-agent-wire-chars 40
                             'macher-agent-orig-beg u1-beg
                             'macher-agent-orig-end u1-end
                             'macher-agent-orig-nonempty t
                             'macher-agent-norm-hash u1-hash)))))
                ;; 1. Simulate editing Turn 1 down to "### @wir23-plan " inside [1..u1-end]
                ;;    and typing new prompt body after u1-end (exact sdfdsfdsf split)
                (delete-region (marker-position u1-beg) (marker-position u1-end))
                (goto-char (point-min))
                (insert "### @wir23-plan ")
                (set-marker u1-end (point))
                (insert "spawn two peers now")
                (expect (macher-agent-wire-last-committed-pos chat-buf (point-max)) :to-be nil)
                (expect (macher-agent-prompt-start-pos (point-max)) :to-equal (point-min))
                ;; 2. Full dry-run activates @wir23-plan, exposes its tool, and drops stale Turn 1
                (let* ((fsm (gptel-request nil :dry-run t :stream t
                                           :transforms gptel-prompt-transform-functions))
                       (inf (gptel-fsm-info fsm))
                       (msgs (macher-agent-existing-prompts-from-data (plist-get inf :data)))
                       (printed (prin1-to-string msgs))
                       (tnames (mapcar #'gptel-tool-name (plist-get inf :tools))))
                  (expect (plist-get inf :inline-skills) :to-equal '(wir23-plan))
                  (expect (member "wir23_plan_tool" tnames) :to-be-truthy)
                  (expect printed :to-match "spawn two peers now")
                  (expect printed :not :to-match "first spawn two sub-agents")
                  (expect (macher-agent-wire-collect-spans wbuf) :to-be nil))
                ;; 3. Unmodified legitimate command-only span (matching norm-hash) is NOT treated as deleted
                (erase-buffer)
                (insert "### @wir23-plan")
                (let* ((cb (copy-marker (point-min) nil))
                       (ce (copy-marker (point-max) nil))
                       (ch (macher-agent-wire-norm-hash chat-buf cb ce))
                       (cmd-sp (list :kind 'user-prompt :nonempty t :orig-beg cb :orig-end ce :norm-hash ch)))
                  (expect (macher-agent-wire--span-deleted-p cmd-sp chat-buf) :to-be nil))))
          (when (buffer-live-p chat-buf)
            (macher-agent-wire-clear-buffer chat-buf))
          (set-default 'gptel--known-presets orig-presets)
          (set-default 'gptel--known-tools orig-tools)))))

  ;; --------------------------------------------------------------------------
  ;; WIR-24: Wire-only push turns above user drafts, prompt suffixes, and
  ;;         pre-horizon marker detachment + Zero-Mem PrunedGoneEverywhere
  ;; --------------------------------------------------------------------------
  (it "WIR-24: fires wire-only push turns above user drafts, detaches pre-horizon markers, and disarms overwritten replace_all"
    (macher-agent-test-with-git-workspace (_root ctx chat-buf)
      (let* ((openai (gptel-make-openai "Wir24OpenAI" :models '(gpt-4o) :stream nil)))
        (unwind-protect
            (with-current-buffer chat-buf
              (markdown-mode)
              (gptel-mode 1)
              (macher-agent-mode 1)
              (setq-local gptel-backend openai)
              (setq-local gptel-model 'gpt-4o)
              (setq-local macher-agent-persistent-context ctx)
              (setf (macher-agent-context-owner-buffer ctx) chat-buf)
              (setq-local macher-agent-wire-backend openai)
              (let ((wbuf (macher-agent-wire-buffer-for chat-buf t)))
                ;; 1. Seed committed Turn 1 + unsent user draft below it
                (insert "### Initial question\n\nInitial answer.")
                (let ((ub (copy-marker 1 nil))
                      (ue (copy-marker 21 nil))
                      (fb (copy-marker 23 nil))
                      (fe (copy-marker (point) nil)))
                  (put-text-property 23 (point) 'gptel 'response)
                  (let ((p (macher-agent-wire--insert-synthetic-span
                            wbuf (point-min) "### Initial question" 'user-prompt 1
                            '((:role "user" :content "Initial question"))
                            (type-of openai) chat-buf ub ue)))
                    (macher-agent-wire--insert-synthetic-span
                     wbuf p "Initial answer." 'model-final 1
                     '((:role "assistant" :content "Initial answer."))
                     (type-of openai) chat-buf fb fe)))
                (setq-local macher-agent-wire-turn-counter 1)
                (goto-char (point-max))
                (insert "\n\n### My unsent user draft...")
                (goto-char (point-max))

                ;; 2. Fire wire-only push turn ABOVE the unsent user draft via send-push-turn
                (let ((fsm (gptel-make-fsm :table (copy-alist gptel-send--transitions)
                                           :handlers (copy-alist gptel-send--handlers))))
                  (cl-letf (((symbol-function 'gptel--url-get-response) #'ignore))
                    (macher-agent-wire-send-push-turn
                     chat-buf
                     "[ASYNC RESULT] Background CLI finished: OK"
                     :stream nil
                     :fsm fsm)
                    (let* ((inf (gptel-fsm-info fsm))
                           (msgs (macher-agent-existing-prompts-from-data (plist-get inf :data)))
                           (cb (plist-get inf :callback)))
                      ;; Wire payload has Turn 1 + synthetic push prompt (NOT the unsent draft!)
                      (expect (plist-get inf :in-place) :to-be t)
                      (expect (length msgs) :to-equal 3)
                      (expect (plist-get (nth 2 msgs) :content) :to-match "Background CLI finished: OK")
                      (expect (prin1-to-string msgs) :not :to-match "My unsent user draft")
                      ;; Stream assistant reply and finish turn
                      (funcall cb "Background task completed cleanly." inf)
                      (gptel--fsm-transition fsm 'DONE)))
                  ;; Reply landed ABOVE the unsent user draft without duplicating ### prefix!
                  (let ((txt (buffer-substring-no-properties (point-min) (point-max))))
                    (expect txt :to-match "Initial answer\\.\n\nBackground task completed cleanly\\.\n\n### My unsent user draft\\.\\.\\.")
                    (expect (string-match-p "### .*### " txt) :to-be nil))
                  ;; Sync spans keeps wire-only push user-prompt alive (WireOnlyPushStaysLive)
                  (macher-agent-wire-sync-spans chat-buf (macher-agent-wire-last-committed-pos chat-buf) openai)
                  (let* ((bundles (macher-agent-wire-build-turn-bundles wbuf chat-buf (point-max) openai))
                         (roles (cl-loop for b in bundles
                                         append (mapcar (lambda (e) (plist-get e :role))
                                                        (plist-get b :entries)))))
                    (expect (length bundles) :to-equal 2)
                    (expect roles :to-equal '("user" "assistant" "user" "assistant"))))

                ;; 3. Wire-only prompt suffix on user send never alters orig-buf
                (let* ((orig-before (buffer-substring-no-properties (point-min) (point-max)))
                       (macher-agent-wire-pending-prompt-suffix "[QUEUED PUSH] Extra event")
                       (fsm-u (gptel-make-fsm :table (copy-alist gptel-send--transitions)
                                              :handlers (copy-alist gptel-send--handlers))))
                  (goto-char (point-max))
                  (gptel-request nil :dry-run t :stream nil
                                 :transforms gptel-prompt-transform-functions
                                 :fsm fsm-u)
                  (let* ((msgs (macher-agent-existing-prompts-from-data (plist-get (gptel-fsm-info fsm-u) :data)))
                         (last-msg (car (last msgs))))
                    (expect (plist-get last-msg :content) :to-match "My unsent user draft")
                    (expect (plist-get last-msg :content) :to-match "Extra event")
                    (expect (buffer-substring-no-properties (point-min) (point-max))
                            :to-equal orig-before)))

                ;; 4. Overwriting staged replace_all with a partial edit disarms :macher-agent-wire-replace-all-done
                (let ((fsm-ov (gptel-make-fsm :state 'TOOL
                                              :table (copy-alist gptel-send--transitions)
                                              :handlers (copy-alist gptel-send--handlers)
                                              :info (list :buffer chat-buf :backend openai))))
                  (setq-local macher-agent-active-fsm fsm-ov)
                  (macher-agent-wire-stage-context-edit chat-buf nil nil nil "Replace all summary")
                  (expect (memq :replace-all (macher-agent-unit-stop-reasons (macher-agent-unit-ensure chat-buf)))
                          :to-be-truthy)
                  (macher-agent-wire-stage-context-edit chat-buf '(1))
                  (expect (memq :replace-all (macher-agent-unit-stop-reasons (macher-agent-unit-ensure chat-buf)))
                          :to-be nil)
                  ;; Rollback clears pending edits even when :macher-agent-turn-started is nil
                  (macher-agent-wire--rollback-turn fsm-ov)
                  (expect macher-agent-wire--pending-context-edits :to-be nil)
                  (setq-local macher-agent-active-fsm nil))

                ;; 5. Horizon advancement detaches orig_buf markers for pre-horizon spans (BoundedOrigMarkersPastHorizon)
                (let ((bundles (macher-agent-wire-build-turn-bundles wbuf chat-buf (point-max) openai)))
                  (macher-agent-wire-resolve-horizon chat-buf bundles 40)
                  (expect macher-agent-wire-horizon-turn-id :not :to-be nil)
                  (let* ((h macher-agent-wire-horizon-turn-id)
                         (pre-spans (cl-remove-if-not
                                     (lambda (s) (and (integerp (plist-get s :turn-id))
                                                      (<= (plist-get s :turn-id) h)))
                                     (macher-agent-wire-collect-spans wbuf))))
                    (expect pre-spans :not :to-be nil)
                    (dolist (sp pre-spans)
                      (expect (plist-get sp :detached) :to-be t)
                      (expect (plist-get sp :orig-beg) :to-be nil)
                      (expect (plist-get sp :orig-end) :to-be nil))))))
          (when (buffer-live-p chat-buf)
            (macher-agent-wire-clear-buffer chat-buf))))))

  (it "WIR-25: closes streaming reasoning fences across tool steps (TRET->WAIT and DONE) and separates new reasoning blocks from prior text"
    (macher-agent-test-reset-env)
    (macher-agent-test-with-git-workspace (_root _ctx chat-buf)
      (let* ((openai (gptel-make-openai "WIR25-OpenAI"
                       :host "mock.local"
                       :stream t
                       :endpoint "/v1/chat/completions"
                       :models '((mock-gpt :capabilities (tool-use) :context-window 128)))))
        (unwind-protect
            (with-current-buffer chat-buf
              (markdown-mode)
              (setq-local gptel-mode t)
              (setq-local gptel-backend openai)
              (setq-local gptel-model 'mock-gpt)
              (setq-local gptel-stream t)
              (setq-local gptel-use-curl nil)
              (setq-local gptel-include-reasoning t)
              (setq-local gptel-include-tool-results nil)
              (macher-agent-setup-gptel-buffer)
              (erase-buffer)
              (insert "### Multi-step reasoning turn")
              (goto-char (point-max))
              (let ((fsm (gptel-make-fsm :table (copy-alist gptel-send--transitions)
                                         :handlers (copy-alist gptel-send--handlers))))
                (gptel-request nil :dry-run t :stream t
                               :transforms gptel-prompt-transform-functions
                               :fsm fsm)
                ;; Enter WAIT #1 via macher-agent-wire--handle-wait
                (let ((inf (gptel-fsm-info fsm)))
                  (plist-put inf :include-reasoning t)
                  (plist-put inf :callback #'gptel-curl--stream-insert-response)
                  (macher-agent-wire--on-fsm-hijack fsm chat-buf)
                  (macher-agent-wire--handle-wait fsm))
                ;; Step 1: stream reasoning then tool call WITHOUT closing (reasoning . t)
                (let* ((inf (gptel-fsm-info fsm))
                       (cb (plist-get inf :callback)))
                  (plist-put inf :reasoning-block 'in)
                  (funcall cb '(reasoning . "Step 1 thought.") inf))
                ;; Re-enter WAIT #2 after tool step (TRET -> WAIT) -> MUST close Step 1 fence!
                (macher-agent-wire--handle-wait fsm)
                ;; Step 2: stream reasoning + visible text without trailing newline -> tool call
                (let* ((inf (gptel-fsm-info fsm))
                       (cb (plist-get inf :callback)))
                  (plist-put inf :reasoning-block 'in)
                  (funcall cb '(reasoning . "Step 2 thought.") inf)
                  (funcall cb '(reasoning . t) inf)
                  (plist-put inf :reasoning-block 'done)
                  (funcall cb "Interim text before tool." inf))
                ;; Re-enter WAIT #3 -> Step 3 opens reasoning right after prior text -> MUST insert blank line!
                (macher-agent-wire--handle-wait fsm)
                (let* ((inf (gptel-fsm-info fsm))
                       (cb (plist-get inf :callback)))
                  (plist-put inf :reasoning-block 'in)
                  (funcall cb '(reasoning . "Step 3 thought ending directly at DONE.") inf))
                ;; Finish turn at DONE while Step 3 reasoning is still 'in -> MUST close Step 3 fence!
                (setf (gptel-fsm-state fsm) 'DONE)
                (macher-agent-wire--capture-done fsm)
                (let ((txt (buffer-substring-no-properties (point-min) (point-max))))
                  ;; Zero mid-line ``` reasoning smash-ups!
                  (expect txt :not :to-match "[^\n]``` reasoning")
                  ;; Step 1 closed before Step 2 opened
                  (expect txt :to-match "Step 1 thought\\.\n```\n\n``` reasoning\nStep 2 thought\\.\n```\n\nInterim text before tool\\.\n\n``` reasoning\nStep 3 thought ending directly at DONE\\.\n```")
                  ;; Exact balanced fence count: 3 opens + 3 closes = 6 lines starting with ```
                  (let ((opens 0)
                        (closes 0))
                    (with-temp-buffer
                      (insert txt)
                      (goto-char (point-min))
                      (while (re-search-forward "^``` reasoning$" nil t)
                        (setq opens (1+ opens)))
                      (goto-char (point-min))
                      (while (re-search-forward "^```$" nil t)
                        (setq closes (1+ closes))))
                    (expect opens :to-equal 3)
                    (expect closes :to-equal 3)))))
          (when (buffer-live-p chat-buf)
            (macher-agent-wire-clear-buffer chat-buf))))))

  (it "WIR-26: removes :reasoning key on TRET->WAIT, drops spurious (reasoning . t), and never leaks reasoning text as wire final reply"
    (macher-agent-test-reset-env)
    (macher-agent-test-with-git-workspace (_root _ctx chat-buf)
      (let* ((openai (gptel-make-openai "WIR26-OpenAI"
                       :host "mock.local"
                       :stream t
                       :endpoint "/v1/chat/completions"
                       :models '((mock-gpt :capabilities (tool-use) :context-window 128))))
             (dummy-tool (gptel-make-tool
                          :name "wir26_tool"
                          :description "Dummy"
                          :args nil
                          :function (lambda () "ok"))))
        (unwind-protect
            (with-current-buffer chat-buf
              (markdown-mode)
              (setq-local gptel-mode t)
              (setq-local gptel-backend openai)
              (setq-local gptel-model 'mock-gpt)
              (setq-local gptel-stream t)
              (setq-local gptel-use-curl nil)
              (setq-local gptel-include-reasoning t)
              (setq-local gptel-include-tool-results nil)
              (macher-agent-setup-gptel-buffer)
              (erase-buffer)
              (insert "### Test spurious close and reasoning-only post-tool reply")
              (goto-char (point-max))
              ;; 1. Step 1 sets :reasoning nil (like gptel-curl--stream-filter), then TRET->WAIT:
              ;;    :reasoning key MUST be removed via cl-remf and spurious (reasoning . t) dropped!
              (let ((fsm1 (gptel-make-fsm :table (copy-alist gptel-send--transitions)
                                          :handlers (copy-alist gptel-send--handlers))))
                (gptel-request nil :dry-run t :stream t
                               :transforms gptel-prompt-transform-functions
                               :fsm fsm1)
                (let ((inf (gptel-fsm-info fsm1)))
                  (plist-put inf :include-reasoning t)
                  (plist-put inf :callback #'gptel-curl--stream-insert-response)
                  (macher-agent-wire--on-fsm-hijack fsm1 chat-buf)
                  (macher-agent-wire--handle-wait fsm1))
                (let* ((inf (gptel-fsm-info fsm1))
                       (cb (plist-get inf :callback)))
                  (plist-put inf :reasoning nil)
                  (plist-put inf :reasoning-block 'in)
                  (funcall cb '(reasoning . "Step 1 thought.") inf)
                  (gptel--inject-prompt
                   openai (plist-get inf :data)
                   (list :role "assistant" :content :null
                         :tool_calls (vector (list :id "c1" :type "function"
                                                   :function (list :name "wir26_tool" :arguments "{}")))))
                  (gptel--inject-prompt
                   openai (plist-get inf :data)
                   (list :role "tool" :tool_call_id "c1" :content "done"))
                  (funcall cb (cons 'tool-result (list (list dummy-tool nil "done"))) inf))
                (macher-agent-wire--handle-wait fsm1)
                ;; :reasoning key MUST be completely absent from plist after TRET->WAIT
                (expect (plist-member (gptel-fsm-info fsm1) :reasoning) :to-be nil)
                ;; Even if a backend emits a stray (reasoning . t) with no open block, drop it!
                (let* ((inf2 (gptel-fsm-info fsm1))
                       (cb2 (plist-get inf2 :callback)))
                  (funcall cb2 '(reasoning . t) inf2)
                  (funcall cb2 "Clean reply without extra fence." inf2))
                (setf (gptel-fsm-state fsm1) 'DONE)
                (macher-agent-wire--capture-done fsm1)
                (let ((txt (buffer-substring-no-properties (point-min) (point-max)))
                      (opens 0)
                      (closes 0))
                  (with-temp-buffer
                    (insert txt)
                    (goto-char (point-min))
                    (while (re-search-forward "^``` reasoning$" nil t) (setq opens (1+ opens)))
                    (goto-char (point-min))
                    (while (re-search-forward "^```$" nil t) (setq closes (1+ closes))))
                  (expect opens :to-equal 1)
                  (expect closes :to-equal 1))
                ;; model-final orig-beg must start AFTER Step 1's closing ``` fence
                (let* ((wbuf (macher-agent-wire-buffer-for chat-buf nil))
                       (f-sp (cl-find 'model-final (macher-agent-wire-collect-spans wbuf)
                                      :key (lambda (s) (plist-get s :kind))))
                       (f-prev (and f-sp (macher-agent-wire--span-preview-text wbuf f-sp chat-buf))))
                  (expect f-prev :to-equal "Clean reply without extra fence.")))
              ;; 2. Reasoning-only post-tool WAIT turn MUST NOT leak reasoning or pre-tool text
              ;;    into final wire entry, and MUST close with "[No visible response]" placeholder.
              (goto-char (point-max))
              (insert "\n\n### Second prompt")
              (goto-char (point-max))
              (let ((fsm2 (gptel-make-fsm :table (copy-alist gptel-send--transitions)
                                          :handlers (copy-alist gptel-send--handlers))))
                (gptel-request nil :dry-run t :stream t
                               :transforms gptel-prompt-transform-functions
                               :fsm fsm2)
                (let ((inf (gptel-fsm-info fsm2)))
                  (plist-put inf :include-reasoning t)
                  (plist-put inf :callback #'gptel-curl--stream-insert-response)
                  (macher-agent-wire--on-fsm-hijack fsm2 chat-buf)
                  (macher-agent-wire--handle-wait fsm2))
                (let* ((inf (gptel-fsm-info fsm2))
                       (cb (plist-get inf :callback)))
                  (funcall cb "Pre-tool status text." inf)
                  (gptel--inject-prompt
                   openai (plist-get inf :data)
                   (list :role "assistant" :content :null
                         :tool_calls (vector (list :id "c2" :type "function"
                                                   :function (list :name "wir26_tool" :arguments "{}")))))
                  (gptel--inject-prompt
                   openai (plist-get inf :data)
                   (list :role "tool" :tool_call_id "c2" :content "[ASYNC HANDOFF]"))
                  (funcall cb (cons 'tool-result (list (list dummy-tool nil "[ASYNC HANDOFF]"))) inf))
                (macher-agent-wire--handle-wait fsm2)
                (let* ((inf2 (gptel-fsm-info fsm2))
                       (cb2 (plist-get inf2 :callback)))
                  (plist-put inf2 :reasoning-block 'in)
                  (funcall cb2 '(reasoning . "Secret chain of thought only.") inf2))
                (setf (gptel-fsm-state fsm2) 'DONE)
                (macher-agent-wire--capture-done fsm2)
                (let* ((wbuf (macher-agent-wire-buffer-for chat-buf nil))
                       (spans (macher-agent-wire-collect-spans wbuf))
                       (finals (cl-remove-if-not
                                (lambda (s) (eq (plist-get s :kind) 'model-final))
                                spans))
                       (last-final (car (last finals)))
                       (last-entry (car (last (plist-get last-final :entries)))))
                  (expect last-final :to-be-truthy)
                  (expect (plist-get last-entry :role) :to-equal "assistant")
                  (expect (plist-get last-entry :content) :to-equal "[No visible response]")
                  (expect (plist-get last-entry :content) :not :to-match "Secret chain of thought")
                  (expect (plist-get last-entry :content) :not :to-match "Pre-tool status")))
              ;; 3. Zero-tool turn with reasoning block + visible reply: inspect_context preview
              ;;    must show the visible reply, not the leading ``` reasoning fence.
              (goto-char (point-max))
              (insert "\n\n### Third prompt")
              (goto-char (point-max))
              (let ((fsm3 (gptel-make-fsm :table (copy-alist gptel-send--transitions)
                                          :handlers (copy-alist gptel-send--handlers))))
                (gptel-request nil :dry-run t :stream t
                               :transforms gptel-prompt-transform-functions
                               :fsm fsm3)
                (let ((inf (gptel-fsm-info fsm3)))
                  (plist-put inf :include-reasoning t)
                  (plist-put inf :callback #'gptel-curl--stream-insert-response)
                  (macher-agent-wire--on-fsm-hijack fsm3 chat-buf)
                  (macher-agent-wire--handle-wait fsm3))
                (let* ((inf3 (gptel-fsm-info fsm3))
                       (cb3 (plist-get inf3 :callback)))
                  (plist-put inf3 :reasoning-block 'in)
                  (funcall cb3 '(reasoning . "Private synthesis thoughts.") inf3)
                  (funcall cb3 '(reasoning . t) inf3)
                  (funcall cb3 "Paris and Madrid." inf3))
                (setf (gptel-fsm-state fsm3) 'DONE)
                (macher-agent-wire--capture-done fsm3)
                (let* ((wbuf (macher-agent-wire-buffer-for chat-buf nil))
                       (finals (cl-remove-if-not
                                (lambda (s) (eq (plist-get s :kind) 'model-final))
                                (macher-agent-wire-collect-spans wbuf)))
                       (last-final (car (last finals)))
                       (prev (and last-final
                                  (macher-agent-wire--span-preview-text wbuf last-final chat-buf))))
                  (expect prev :to-equal "Paris and Madrid."))))
          (when (buffer-live-p chat-buf)
            (macher-agent-wire-clear-buffer chat-buf))))))

  ;; --------------------------------------------------------------------------
  ;; WIR-27: replace_all preserves Org preamble, Local Variables footer, and trailing user drafts
  ;; --------------------------------------------------------------------------
  (it "WIR-27: preserves Org preambles, Local Variables footers, and trailing user drafts on replace_all"
    (let ((backend (gptel-make-openai "WIR27-Mock" :stream nil :models '(mock-model))))
      ;; 1. Org mode top-of-file :PROPERTIES: drawer and #+KEYWORD: preamble preserved
      (with-temp-buffer
        (org-mode)
        (let* ((orig-buf (current-buffer))
               (preamble ":PROPERTIES:\n:GPTEL_MODEL: mock-model\n:END:\n#+title: Architecture Notes\n#+startup: showall\n"))
          (setq-local gptel-backend backend)
          (setq-local macher-agent-wire-backend backend)
          (insert preamble "\n*** Old org question\n\nOld org answer")
          (unwind-protect
              (progn
                (macher-agent-wire-stage-context-edit orig-buf nil nil nil "Distilled org state.")
                (macher-agent-wire-apply-pending-context-edits orig-buf)
                (let* ((txt (buffer-substring-no-properties (point-min) (point-max)))
                       (wbuf (macher-agent-wire-buffer-for orig-buf nil))
                       (sum-pos (string-match "Distilled org state\\." txt)))
                  (expect txt
                          :to-equal (concat preamble
                                            "\n*** [Compacted Context]\n\nDistilled org state.\n\n*** "))
                  (expect (get-text-property (1+ sum-pos) 'gptel) :to-equal 'response)
                  (expect (alist-get 'response (gptel--get-buffer-bounds))
                          :to-equal (list (list (1+ sum-pos)
                                                (+ 1 sum-pos (length "Distilled org state.")))))
                  ;; sync-spans must not emit a gap span for the preserved Org preamble
                  (macher-agent-wire-sync-spans orig-buf (point-max) backend)
                  (expect (cl-remove-if-not (lambda (s) (eq (plist-get s :kind) 'gap))
                                            (macher-agent-wire-collect-spans wbuf))
                          :to-be nil)
                  (expect (length (macher-agent-wire-build-turn-bundles wbuf orig-buf (point-max) backend))
                          :to-equal 1)))
            (macher-agent-wire-clear-buffer orig-buf))))

      ;; 2. Markdown Local Variables footer (and externalised bounds comment) preserved at bottom
      (with-temp-buffer
        (markdown-mode)
        (let* ((orig-buf (current-buffer))
               (footer (concat "<!-- macher-agent-gptel-bounds: ((response (19 29))) -->\n"
                               "<!-- Local Variables: -->\n"
                               "<!-- gptel-model: mock-model -->\n"
                               "<!-- End: -->\n")))
          (setq-local gptel-backend backend)
          (setq-local macher-agent-wire-backend backend)
          (insert "### Old question\n\nOld answer\n\n### \n\n" footer)
          (unwind-protect
              (progn
                (macher-agent-wire-stage-context-edit orig-buf nil nil nil "Distilled md state.")
                (macher-agent-wire-apply-pending-context-edits orig-buf)
                (let* ((txt (buffer-substring-no-properties (point-min) (point-max)))
                       (wbuf (macher-agent-wire-buffer-for orig-buf nil))
                       (expected-head "### [Compacted Context]\n\nDistilled md state.\n\n### "))
                  (expect txt :to-equal (concat expected-head "\n\n" footer))
                  ;; Point sits at ready prompt right ABOVE the preserved footer
                  (expect (point) :to-equal (1+ (length expected-head)))
                  (macher-agent-wire-sync-spans orig-buf (point-max) backend)
                  (expect (cl-remove-if-not (lambda (s) (eq (plist-get s :kind) 'gap))
                                            (macher-agent-wire-collect-spans wbuf))
                          :to-be nil)
                  (expect (length (macher-agent-wire-build-turn-bundles wbuf orig-buf (point-max) backend))
                          :to-equal 1)))
            (macher-agent-wire-clear-buffer orig-buf))))

      ;; 3. Trailing unsent user draft preserved after active-end-pos without duplicating ### prefix
      (with-temp-buffer
        (markdown-mode)
        (let ((orig-buf (current-buffer)))
          (setq-local gptel-backend backend)
          (setq-local macher-agent-wire-backend backend)
          (insert "### Old question\n\nOld answer")
          (let ((active-end (point)))
            ;; Simulate gptel--handle-post-insert having inserted "\n\n### " before user's draft
            (insert "\n\n### \n\n### My unsent follow-up question")
            (unwind-protect
                (progn
                  (macher-agent-wire-stage-context-edit orig-buf nil nil nil "Distilled state.")
                  (macher-agent-wire-apply-pending-context-edits orig-buf nil active-end)
                  (expect (buffer-substring-no-properties (point-min) (point-max))
                          :to-equal "### [Compacted Context]\n\nDistilled state.\n\n### My unsent follow-up question")
                  (expect (point) :to-equal (point-max)))
              (macher-agent-wire-clear-buffer orig-buf)))))

      ;; 4. Bare post-insert "\n\n### " alone after active-end-pos is discarded; unprefixed draft gets single prefix
      (with-temp-buffer
        (markdown-mode)
        (let ((orig-buf (current-buffer)))
          (setq-local gptel-backend backend)
          (setq-local macher-agent-wire-backend backend)
          (insert "### Old question\n\nOld answer")
          (let ((active-end (point)))
            (insert "\n\n### ")
            (unwind-protect
                (progn
                  (macher-agent-wire-stage-context-edit orig-buf nil nil nil "Clean state.")
                  (macher-agent-wire-apply-pending-context-edits orig-buf nil active-end)
                  (expect (buffer-substring-no-properties (point-min) (point-max))
                          :to-equal "### [Compacted Context]\n\nClean state.\n\n### "))
              (macher-agent-wire-clear-buffer orig-buf)))))

      (with-temp-buffer
        (markdown-mode)
        (let ((orig-buf (current-buffer)))
          (setq-local gptel-backend backend)
          (setq-local macher-agent-wire-backend backend)
          (insert "### Old question\n\nOld answer")
          (let ((active-end (point)))
            (insert "\n\nUnsent draft without prefix")
            (unwind-protect
                (progn
                  (macher-agent-wire-stage-context-edit orig-buf nil nil nil "Clean state 2.")
                  (macher-agent-wire-apply-pending-context-edits orig-buf nil active-end)
                  (expect (buffer-substring-no-properties (point-min) (point-max))
                          :to-equal "### [Compacted Context]\n\nClean state 2.\n\n### Unsent draft without prefix"))
              (macher-agent-wire-clear-buffer orig-buf)))))))

  ;; --------------------------------------------------------------------------
  ;; WIR-28: replace_all single-step undo and read-only buffer detached fallback
  ;; --------------------------------------------------------------------------
  (it "WIR-28: supports single-step undo on replace_all and falls back safely on read-only buffers"
    (let ((backend (gptel-make-openai "WIR28-Mock" :stream nil :models '(mock-model))))
      ;; 1. Single-step (undo) restores pre-compaction buffer contents verbatim
      (with-temp-buffer
        (markdown-mode)
        (let ((orig-buf (current-buffer)))
          (setq-local gptel-backend backend)
          (setq-local macher-agent-wire-backend backend)
          (setq buffer-undo-list nil)
          (insert "### Original prompt\n\nOriginal reply.")
          (put-text-property 22 (point-max) 'gptel 'response)
          (undo-boundary)
          (unwind-protect
              (progn
                (macher-agent-wire-stage-context-edit orig-buf nil nil nil "Compacted state.")
                (macher-agent-wire-apply-pending-context-edits orig-buf)
                (expect (buffer-substring-no-properties (point-min) (point-max))
                        :to-equal "### [Compacted Context]\n\nCompacted state.\n\n### ")
                ;; One undo step restores the full pre-compaction conversation
                (let ((last-command nil))
                  (undo))
                (expect (buffer-substring-no-properties (point-min) (point-max))
                        :to-equal "### Original prompt\n\nOriginal reply.")
                (expect (get-text-property 22 'gptel) :to-equal 'response))
            (macher-agent-wire-clear-buffer orig-buf))))

      ;; 2. Read-only buffer gracefully falls back to detached wire-only replacement
      (with-temp-buffer
        (markdown-mode)
        (let ((orig-buf (current-buffer)))
          (setq-local gptel-backend backend)
          (setq-local macher-agent-wire-backend backend)
          (insert "### Locked turn\n\nLocked answer.")
          (setq-local buffer-read-only t)
          (unwind-protect
              (progn
                (macher-agent-wire-stage-context-edit orig-buf nil nil nil "Detached summary.")
                (macher-agent-wire-apply-pending-context-edits orig-buf)
                (let* ((wbuf (macher-agent-wire-buffer-for orig-buf nil))
                       (spans (macher-agent-wire-collect-spans wbuf)))
                  ;; Read-only orig-buf stayed unmodified
                  (expect (buffer-substring-no-properties (point-min) (point-max))
                          :to-equal "### Locked turn\n\nLocked answer.")
                  ;; Wire buffer holds detached Turn 1 summary and detached display range
                  (expect macher-agent-wire--detached-ranges :to-be-truthy)
                  (expect (length spans) :to-equal 2)
                  (dolist (sp spans)
                    (expect (plist-get sp :detached) :to-be t))
                  (expect (with-current-buffer wbuf
                            (buffer-substring-no-properties (point-min) (point-max)))
                          :to-match "Detached summary\\.")
                  (macher-agent-wire-sync-spans orig-buf (point-max) backend)
                  (expect (length (macher-agent-wire-build-turn-bundles wbuf orig-buf (point-max) backend))
                          :to-equal 1)))
            (setq-local buffer-read-only nil)
            (macher-agent-wire-clear-buffer orig-buf))))))

  ;; --------------------------------------------------------------------------
  ;; WIR-29: Narrowed buffers, quoted Local Variables prose, and non-empty response prefix
  ;; --------------------------------------------------------------------------
  (it "WIR-29: handles narrowed replace_all, quoted Local Variables prose, and non-empty response prefixes safely"
    (let ((backend (gptel-make-openai "WIR29-Mock" :stream nil :models '(mock-model)))
          (empty-hash (sxhash-equal ""))
          (lv (concat "Local " "Variables:")))
      ;; 1a. Writable narrowed Markdown buffer widens cleanly, replaces full body, and hashes non-empty
      (with-temp-buffer
        (markdown-mode)
        (let ((orig-buf (current-buffer)))
          (setq-local gptel-backend backend)
          (setq-local macher-agent-wire-backend backend)
          (insert "### Old turn 1\n\nOld reply 1\n\n")
          (let ((n-beg (point)))
            (insert "### Old turn 2\n\nOld reply 2")
            (narrow-to-region n-beg (point-max)))
          (unwind-protect
              (progn
                (macher-agent-wire-stage-context-edit orig-buf nil nil nil "Narrowed md summary.")
                (macher-agent-wire-apply-pending-context-edits orig-buf)
                (let* ((wbuf (macher-agent-wire-buffer-for orig-buf nil))
                       (spans (macher-agent-wire-collect-spans wbuf)))
                  (expect (buffer-narrowed-p) :to-be nil)
                  (expect (buffer-substring-no-properties (point-min) (point-max))
                          :to-equal "### [Compacted Context]\n\nNarrowed md summary.\n\n### ")
                  (expect (point) :to-equal (point-max))
                  (expect (length spans) :to-equal 2)
                  (dolist (sp spans)
                    (expect (plist-get sp :detached) :to-be nil)
                    (expect (plist-get sp :norm-hash) :not :to-equal empty-hash))
                  (macher-agent-wire-sync-spans orig-buf (point-max) backend)
                  (expect (cl-remove-if-not (lambda (s) (eq (plist-get s :kind) 'gap))
                                            (macher-agent-wire-collect-spans wbuf))
                          :to-be nil)
                  (expect (length (macher-agent-wire-build-turn-bundles wbuf orig-buf (point-max) backend))
                          :to-equal 1)))
            (macher-agent-wire-clear-buffer orig-buf))))

      ;; 1b. Writable narrowed Org buffer widens, preserves preamble, and hashes non-empty
      (with-temp-buffer
        (org-mode)
        (let* ((orig-buf (current-buffer))
               (preamble ":PROPERTIES:\n:GPTEL_MODEL: mock-model\n:END:\n#+title: Narrowed Org\n"))
          (setq-local gptel-backend backend)
          (setq-local macher-agent-wire-backend backend)
          (insert preamble "\n*** Old org 1\n\nOld org reply 1\n\n")
          (let ((n-beg (point)))
            (insert "*** Old org 2\n\nOld org reply 2")
            (narrow-to-region n-beg (point-max)))
          (unwind-protect
              (progn
                (macher-agent-wire-stage-context-edit orig-buf nil nil nil "Narrowed org summary.")
                (macher-agent-wire-apply-pending-context-edits orig-buf)
                (let* ((wbuf (macher-agent-wire-buffer-for orig-buf nil))
                       (spans (macher-agent-wire-collect-spans wbuf)))
                  (expect (buffer-narrowed-p) :to-be nil)
                  (expect (buffer-substring-no-properties (point-min) (point-max))
                          :to-equal (concat preamble
                                            "\n*** [Compacted Context]\n\nNarrowed org summary.\n\n*** "))
                  (dolist (sp spans)
                    (expect (plist-get sp :norm-hash) :not :to-equal empty-hash))
                  (macher-agent-wire-sync-spans orig-buf (point-max) backend)
                  (expect (cl-remove-if-not (lambda (s) (eq (plist-get s :kind) 'gap))
                                            (macher-agent-wire-collect-spans wbuf))
                          :to-be nil)))
            (macher-agent-wire-clear-buffer orig-buf))))

      ;; 1c. Read-only narrowed buffer detaches the FULL widened range so widening never resurrects gaps
      (with-temp-buffer
        (markdown-mode)
        (let ((orig-buf (current-buffer)))
          (setq-local gptel-backend backend)
          (setq-local macher-agent-wire-backend backend)
          (insert "### Locked turn 1\n\nLocked reply 1\n\n")
          (let ((n-beg (point)))
            (insert "### Locked turn 2\n\nLocked reply 2")
            (narrow-to-region n-beg (point-max)))
          (setq-local buffer-read-only t)
          (unwind-protect
              (progn
                (macher-agent-wire-stage-context-edit orig-buf nil nil nil "Locked detached summary.")
                (macher-agent-wire-apply-pending-context-edits orig-buf)
                (widen)
                (let ((wbuf (macher-agent-wire-buffer-for orig-buf nil)))
                  (macher-agent-wire-sync-spans orig-buf (point-max) backend)
                  (expect (cl-remove-if-not (lambda (s) (eq (plist-get s :kind) 'gap))
                                            (macher-agent-wire-collect-spans wbuf))
                          :to-be nil)
                  (expect (length (macher-agent-wire-build-turn-bundles wbuf orig-buf (point-max) backend))
                          :to-equal 1)))
            (setq-local buffer-read-only nil)
            (macher-agent-wire-clear-buffer orig-buf))))

      ;; 2a. Quoted file-local header / "Front End:" in user prose is NOT treated as a footer
      (with-temp-buffer
        (markdown-mode)
        (let ((orig-buf (current-buffer)))
          (setq-local gptel-backend backend)
          (setq-local macher-agent-wire-backend backend)
          (insert "### Discuss " lv "\nSome notes\nFront End:")
          (unwind-protect
              (progn
                (macher-agent-wire-stage-context-edit orig-buf nil nil nil "Clean prose summary.")
                (macher-agent-wire-apply-pending-context-edits orig-buf)
                (expect (buffer-substring-no-properties (point-min) (point-max))
                        :to-equal "### [Compacted Context]\n\nClean prose summary.\n\n### "))
            (macher-agent-wire-clear-buffer orig-buf))))

      ;; 2b. Unpropertied prompt with HTML opener + 'response ending in "<!-- End: -->"
      (with-temp-buffer
        (markdown-mode)
        (let ((orig-buf (current-buffer)))
          (setq-local gptel-backend backend)
          (setq-local macher-agent-wire-backend backend)
          (insert "### Check <!-- " lv " -->\n\n")
          (let ((rbeg (point)))
            (insert "Sure, here is the end.\n<!-- End: -->")
            (put-text-property rbeg (point) 'gptel 'response))
          (unwind-protect
              (progn
                (macher-agent-wire-stage-context-edit orig-buf nil nil nil "No reply footer leak.")
                (macher-agent-wire-apply-pending-context-edits orig-buf)
                (expect (buffer-substring-no-properties (point-min) (point-max))
                        :to-equal "### [Compacted Context]\n\nNo reply footer leak.\n\n### "))
            (macher-agent-wire-clear-buffer orig-buf))))

      ;; 2c. Quoted block preceding a real HTML or generic footer preserves ONLY the real footer
      (dolist (real-footer (list (concat "<!-- " lv " -->\n"
                                         "<!-- gptel-model: mock-model -->\n"
                                         "<!-- End: -->\n")
                                 (concat "# " lv "\n"
                                         "# gptel-model: mock-model\n"
                                         "# End:\n")))
        (with-temp-buffer
          (markdown-mode)
          (let ((orig-buf (current-buffer)))
            (setq-local gptel-backend backend)
            (setq-local macher-agent-wire-backend backend)
            (insert "### Example:\n" lv "\nmode: org\nEnd:\n\n" real-footer)
            (unwind-protect
                (progn
                  (macher-agent-wire-stage-context-edit orig-buf nil nil nil "Only real footer kept.")
                  (macher-agent-wire-apply-pending-context-edits orig-buf)
                  (expect (buffer-substring-no-properties (point-min) (point-max))
                          :to-equal (concat "### [Compacted Context]\n\nOnly real footer kept.\n\n### \n\n"
                                            real-footer)))
              (macher-agent-wire-clear-buffer orig-buf)))))

      ;; 3. Non-empty gptel-response-prefix-string round-trips cleanly with zero spurious gap spans
      (let ((gptel-response-prefix-alist '((markdown-mode . "Assistant: "))))
        (with-temp-buffer
          (markdown-mode)
          (let ((orig-buf (current-buffer)))
            (setq-local gptel-backend backend)
            (setq-local macher-agent-wire-backend backend)
            (insert "### Old turn\n\nAssistant: Old reply.")
            (unwind-protect
                (progn
                  (macher-agent-wire-stage-context-edit orig-buf nil nil nil "Prefixed summary.")
                  (macher-agent-wire-apply-pending-context-edits orig-buf)
                  (let* ((txt (buffer-substring-no-properties (point-min) (point-max)))
                         (wbuf (macher-agent-wire-buffer-for orig-buf nil))
                         (sum-pos (string-match "Prefixed summary\\." txt)))
                    (expect txt
                            :to-equal "### [Compacted Context]\n\nAssistant: Prefixed summary.\n\n### ")
                    (expect (get-text-property (1+ sum-pos) 'gptel) :to-equal 'response)
                    (expect (get-text-property sum-pos 'gptel) :to-be nil)
                    (macher-agent-wire-sync-spans orig-buf (point-max) backend)
                    (expect (cl-remove-if-not (lambda (s) (eq (plist-get s :kind) 'gap))
                                              (macher-agent-wire-collect-spans wbuf))
                            :to-be nil)
                    (expect (length (macher-agent-wire-build-turn-bundles wbuf orig-buf (point-max) backend))
                            :to-equal 1)))
              (macher-agent-wire-clear-buffer orig-buf)))))))

  ;; --------------------------------------------------------------------------
  ;; WIR-30: Quantised in-flight open-turn horizon pruning & multi-provider safety
  ;; --------------------------------------------------------------------------
  (it "WIR-30: prunes overflowing open-turn tool loops in quantised epochs across Gemini, Anthropic, and OpenAI while preserving KV cache and lossless wbuf"
    (macher-agent-test-with-git-workspace (_root ctx _owner-buf
                                                 `(("macher-agent-core.el" . ,(make-string 4200 ?x))))
      (let* ((gptel--known-backends nil)
             (orig-presets (copy-alist (default-value 'gptel--known-presets)))
             (orig-tools (copy-tree (default-value 'gptel--known-tools)))
             (gemini (gptel-make-gemini "WireGeminiOpenHorizon"
                       :models '(gemini-3.1-pro-preview)
                       :stream t))
             (anthropic (gptel-make-anthropic "WireAnthOpenHorizon"
                          :models '(claude-3-7-sonnet-20250219)))
             (openai (gptel-make-openai "WireOpenAIOpenHorizon"
                       :models '(gpt-4o)))
             (responses (gptel-make-openai-responses "WireRespOpenHorizon"
                          :models '(gpt-5))))
        (unwind-protect
            (progn
              ;; 1. End-to-end real Gemini FSM over 9 sequential tool steps under an 18,000-char horizon
              (let ((chat-buf (generate-new-buffer "*wir30-gemini-open*"))
                    (step-snaps nil)
                    (step-evicted nil))
                (unwind-protect
                    (with-current-buffer chat-buf
                      (setq-local default-directory (macher-agent-context-project-root ctx))
                      (markdown-mode)
                      (gptel-mode 1)
                      (macher-agent-mode 1)
                      (setq-local gptel-backend gemini)
                      (setq-local gptel-model 'gemini-3.1-pro-preview)
                      (setq-local gptel-stream t)
                      (setq-local macher-agent-horizon-max-tokens 6000) ; 6000 * 3 = 18,000 chars
                      (setq-local macher-agent-context-compaction-ratio 0.40) ; target <= 10,800 chars
                      (macher-agent-initialize-skills ctx)
                      (macher-agent-test--install-wire-ro-preset)
                      (insert "### @wire-ro run long multi-step shell audit\n\n")
                      ;; Capture each WAIT :contents right as gptel sends it
                      (let ((orig-handle-wait (symbol-function 'gptel--handle-wait)))
                        (cl-letf (((symbol-function 'gptel--handle-wait)
                                   (lambda (fsm)
                                     (let* ((inf (gptel-fsm-info fsm))
                                            (c (plist-get (plist-get inf :data) :contents)))
                                       (push (macher-agent-wire-deep-copy-data c) step-snaps)
                                       (push (or (plist-get inf :macher-agent-wire-open-evicted-steps) 0)
                                             step-evicted))
                                     (funcall orig-handle-wait fsm))))
                          (let* ((res (macher-agent-test--simulate-gemini-tool-turn
                                       chat-buf gemini :steps 9 :stream t
                                       :final-text "Audit complete after open-turn epochs."))
                                 (t1-contents (plist-get res :turn1-contents))
                                 (snaps (nreverse step-snaps))
                                 (evicted-seq (nreverse step-evicted))
                                 (wbuf (macher-agent-wire-buffer-for chat-buf nil)))
                            ;; 1 initial WAIT + 9 post-tool WAITs = 10 sends
                            (expect (length snaps) :to-equal 10)
                            ;; Multiple quantised epochs must have fired (not every step, and cumulative > 0)
                            (let ((final-evicted (car (last evicted-seq)))
                                  (epoch-jumps 0))
                              (expect final-evicted :to-be-greater-than 3)
                              (cl-loop for prev in evicted-seq
                                       for cur in (cdr evicted-seq)
                                       when (> cur prev) do (cl-incf epoch-jumps))
                              ;; Expect at least 2 distinct epochs, strictly fewer than 9 steps
                              (expect epoch-jumps :to-be-greater-than 1)
                              (expect epoch-jumps :to-be-less-than 6))
                            ;; Every snapshot stays within horizon and has valid Gemini role alternation,
                            ;; preserved user prompt at index 0, and at most one eviction alert pair
                            (dolist (snap snaps)
                              (expect (macher-agent-wire-estimate-chars (append snap nil))
                                      :to-be-less-than 18001)
                              (expect (plist-get (aref (plist-get (aref snap 0) :parts) 0) :text)
                                      :to-equal "run long multi-step shell audit")
                              (let ((alert-count 0))
                                (dotimes (k (length snap))
                                  (let* ((entry (aref snap k))
                                         (role (plist-get entry :role))
                                         (expected-role (if (cl-evenp k) "user" "model")))
                                    (expect role :to-equal expected-role)
                                    (when (and (equal role "model")
                                               (cl-some (lambda (p)
                                                          (and (stringp (plist-get p :text))
                                                               (string-match-p "evicted [0-9]+ earlier in-flight"
                                                                               (plist-get p :text))))
                                                        (append (plist-get entry :parts) nil)))
                                      (cl-incf alert-count))))
                                (expect alert-count :to-be-less-than 2)))
                            ;; Between epochs (when evicted count did not increase), the prefix of snap_N
                            ;; must be byte-for-byte identical to snap_{N-1} (KV cache hit invariant!)
                            (let ((cached-transitions 0))
                              (dotimes (idx (1- (length snaps)))
                                (when (and (> idx 0)
                                           (= (nth idx evicted-seq) (nth (1+ idx) evicted-seq)))
                                  (let ((prev-s (nth idx snaps))
                                        (cur-s (nth (1+ idx) snaps)))
                                    (expect (seq-subseq cur-s 0 (length prev-s))
                                            :to-equal prev-s)
                                    (cl-incf cached-transitions))))
                              (expect cached-transitions :to-be-greater-than 0))
                            ;; Final snapshot preserves thoughtSignature on every remaining functionCall
                            (let* ((last-snap (car (last snaps)))
                                   (fc-count 0)
                                   (sig-count 0))
                              (cl-loop for entry across last-snap do
                                       (cl-loop for p across (plist-get entry :parts) do
                                                (when (plist-get p :functionCall)
                                                  (cl-incf fc-count)
                                                  (when (plist-get p :thoughtSignature)
                                                    (cl-incf sig-count)))))
                              (expect fc-count :to-be-greater-than 0)
                              (expect sig-count :to-equal fc-count))
                            ;; Lossless shadow buffer text STILL holds all 9 steps (including evicted Step 1!)
                            (with-current-buffer wbuf
                              (expect (buffer-string) :to-match "Inspecting Step 1")
                              (expect (buffer-string) :to-match "Inspecting Step 9"))
                            ;; Turn 2 replays Turn 1's bounded entries byte-identically with valid alternation
                            (goto-char (point-max))
                            (insert "@wire-ro follow up\n\n")
                            (goto-char (point-max))
                            (let* ((dry-fsm (gptel-request nil
                                              :dry-run t
                                              :stream t
                                              :transforms gptel-prompt-transform-functions))
                                   (dry-c (plist-get (plist-get (gptel-fsm-info dry-fsm) :data) :contents)))
                              (expect (seq-subseq dry-c 0 (length t1-contents)) :to-equal t1-contents)
                              (expect (length dry-c) :to-equal (1+ (length t1-contents))))))))
                  (when (buffer-live-p chat-buf) (kill-buffer chat-buf))))

              ;; 2. In-flight deduplication omits older duplicate tool results before dropping steps
              (with-temp-buffer
                (let* ((orig-buf (current-buffer))
                       (macher-agent-max-duplicate-tools 1)
                       (dup-res (make-string 1200 ?d))
                       (mk-step (lambda (cid)
                                  (list
                                   (list :role "model"
                                         :parts (vector (list :functionCall
                                                              (list :name "get_current_datetime"
                                                                    :args (list :tz "UTC"))
                                                              :id cid)))
                                   (list :role "user"
                                         :parts (vector (list :functionResponse
                                                              (list :name "get_current_datetime"
                                                                    :response (list :content dup-res))))))))
                       (entries (append (list (list :role "user" :parts (vector (list :text "Check time"))))
                                        (funcall mk-step "c1")
                                        (funcall mk-step "c2")
                                        (funcall mk-step "c3")))
                       (data (list :contents (vconcat entries)))
                       (info (list :buffer orig-buf
                                   :backend gemini
                                   :model 'gemini-3.1-pro-preview
                                   :data data
                                   :macher-agent-wire-prefix-len 0
                                   :macher-agent-wire-user-len 1
                                   :macher-agent-wire-open-evicted-steps 0
                                   :macher-agent-wire-open-alert-len 0)))
                  ;; Set budget below 3*1200 (~4200) but above 1*1200 + 2 stubs (~2000)
                  (setq-local macher-agent-horizon-max-tokens 1000) ; 3000 chars
                  (let* ((upd (macher-agent-wire--prune-open-turn-data orig-buf info))
                         (new-c (plist-get (plist-get upd :data) :contents))
                         (json-out (gptel--json-encode new-c)))
                    (expect upd :not :to-be nil)
                    ;; All 3 steps remain (0 evicted), while older 2 results were deduplicated
                    (expect (plist-get upd :macher-agent-wire-open-evicted-steps) :to-equal 0)
                    (expect (length new-c) :to-equal 7)
                    (expect json-out :to-match "omitted")
                    (expect json-out :to-match "duplicate")
                    (expect (plist-get (plist-get (plist-get (aref (plist-get (aref new-c 2) :parts) 0) :functionResponse) :response) :content)
                            :to-match "duplicate")
                    (expect (plist-get (plist-get (plist-get (aref (plist-get (aref new-c 6) :parts) 0) :functionResponse) :response) :content)
                            :to-equal dup-res)
                    (expect (macher-agent-wire-estimate-chars (append new-c nil))
                            :to-be-less-than 3001))))

              ;; 3. Multi-provider atomic grouping: Anthropic, OpenAI Chat (with system + parallel tools), OpenAI Responses
              (with-temp-buffer
                (let ((orig-buf (current-buffer))
                      (big (make-string 1600 ?z)))
                  (setq-local macher-agent-horizon-max-tokens 1000) ; 3000 chars, target 1800
                  (setq-local macher-agent-context-compaction-ratio 0.40)

                  ;; 3a. Anthropic (:messages with tool_use/tool_result)
                  (let* ((anth-msgs
                          (vector
                           (list :role "user" :content (vector (list :type "text" :text "Audit Anth")))
                           (list :role "assistant" :content (vector (list :type "tool_use" :id "t1" :name "sh" :input '(:cmd "a"))))
                           (list :role "user" :content (vector (list :type "tool_result" :tool_use_id "t1" :content big)))
                           (list :role "assistant" :content (vector (list :type "tool_use" :id "t2" :name "sh" :input '(:cmd "b"))))
                           (list :role "user" :content (vector (list :type "tool_result" :tool_use_id "t2" :content big)))
                           (list :role "assistant" :content (vector (list :type "tool_use" :id "t3" :name "sh" :input '(:cmd "c"))))
                           (list :role "user" :content (vector (list :type "tool_result" :tool_use_id "t3" :content "latest")))))
                         (upd (macher-agent-wire--prune-open-turn-data
                               orig-buf (list :buffer orig-buf :backend anthropic :model 'claude-3-7-sonnet-20250219
                                              :data (list :messages anth-msgs)
                                              :macher-agent-wire-prefix-len 0 :macher-agent-wire-user-len 1
                                              :macher-agent-wire-open-evicted-steps 0 :macher-agent-wire-open-alert-len 0)))
                         (res-m (plist-get (plist-get upd :data) :messages)))
                    (expect (plist-get upd :macher-agent-wire-open-evicted-steps) :to-equal 2)
                    ;; [user, alert-asst, alert-user, step3-asst, step3-user] = 5 entries
                    (expect (length res-m) :to-equal 5)
                    (expect (mapcar (lambda (m) (plist-get m :role)) (append res-m nil))
                            :to-equal '("user" "assistant" "user" "assistant" "user"))
                    (expect (plist-get (aref (plist-get (aref res-m 4) :content) 0) :tool_use_id)
                            :to-equal "t3"))

                  ;; 3b. OpenAI Chat (:messages preserving leading system + parallel tool messages)
                  (let* ((oai-msgs
                          (vector
                           (list :role "system" :content "System rules")
                           (list :role "user" :content "Audit OpenAI")
                           (list :role "assistant" :tool_calls
                                 (vector (list :id "p1" :type "function" :function (list :name "r" :arguments "{\"a\":1}"))
                                         (list :id "p2" :type "function" :function (list :name "r" :arguments "{\"a\":2}"))))
                           (list :role "tool" :tool_call_id "p1" :content big)
                           (list :role "tool" :tool_call_id "p2" :content big)
                           (list :role "assistant" :tool_calls
                                 (vector (list :id "p3" :type "function" :function (list :name "r" :arguments "{\"a\":3}"))))
                           (list :role "tool" :tool_call_id "p3" :content "final-oai")))
                         (upd (macher-agent-wire--prune-open-turn-data
                               orig-buf (list :buffer orig-buf :backend openai :model 'gpt-4o
                                              :data (list :messages oai-msgs)
                                              :macher-agent-wire-prefix-len 0 :macher-agent-wire-user-len 1
                                              :macher-agent-wire-open-evicted-steps 0 :macher-agent-wire-open-alert-len 0)))
                         (res-m (plist-get (plist-get upd :data) :messages)))
                    (expect (plist-get upd :macher-agent-wire-open-evicted-steps) :to-equal 1)
                    ;; [system, user, alert-asst, alert-user, step2-asst, step2-tool] = 6 entries
                    (expect (length res-m) :to-equal 6)
                    (expect (mapcar (lambda (m) (plist-get m :role)) (append res-m nil))
                            :to-equal '("system" "user" "assistant" "user" "assistant" "tool"))
                    (expect (plist-get (aref res-m 5) :tool_call_id) :to-equal "p3"))

                  ;; 3c. OpenAI Responses (:input with reasoning + function_call + function_call_output)
                  (let* ((resp-in
                          (vector
                           (list :role "user" :content "Audit Responses")
                           (list :type "reasoning" :summary (vector (list :text "think1")))
                           (list :type "function_call" :call_id "r1" :name "sh" :arguments "{\"c\":1}")
                           (list :type "function_call_output" :call_id "r1" :output (concat big big))
                           (list :type "function_call" :call_id "r2" :name "sh" :arguments "{\"c\":2}")
                           (list :type "function_call_output" :call_id "r2" :output "final-resp")))
                         (upd (macher-agent-wire--prune-open-turn-data
                               orig-buf (list :buffer orig-buf :backend responses :model 'gpt-5
                                              :data (list :input resp-in)
                                              :macher-agent-wire-prefix-len 0 :macher-agent-wire-user-len 1
                                              :macher-agent-wire-open-evicted-steps 0 :macher-agent-wire-open-alert-len 0)))
                         (res-in (plist-get (plist-get upd :data) :input)))
                    (expect (plist-get upd :macher-agent-wire-open-evicted-steps) :to-equal 1)
                    ;; [user, alert-asst, alert-user, fc-r2, fco-r2] = 5 entries
                    (expect (length res-in) :to-equal 5)
                    (expect (plist-get (aref res-in 3) :call_id) :to-equal "r2")
                    (expect (plist-get (aref res-in 4) :call_id) :to-equal "r2"))

                  ;; 4. Opt-out toggle disables open-turn pruning cleanly
                  (let ((macher-agent-wire-open-turn-horizon-enabled nil))
                    (expect (macher-agent-wire--prune-open-turn-data
                             orig-buf (list :buffer orig-buf :backend openai :model 'gpt-4o
                                            :data (list :messages
                                                        (vector
                                                         (list :role "user" :content "u")
                                                         (list :role "assistant" :tool_calls (vector (list :id "x1" :type "function" :function (list :name "r" :arguments "{}"))))
                                                         (list :role "tool" :tool_call_id "x1" :content (concat big big))
                                                         (list :role "assistant" :tool_calls (vector (list :id "x2" :type "function" :function (list :name "r" :arguments "{\"n\":2}"))))
                                                         (list :role "tool" :tool_call_id "x2" :content "ok")))
                                            :macher-agent-wire-prefix-len 0 :macher-agent-wire-user-len 1
                                            :macher-agent-wire-open-evicted-steps 0 :macher-agent-wire-open-alert-len 0))
                            :to-be nil)))))
          (set-default 'gptel--known-presets orig-presets)
          (set-default 'gptel--known-tools orig-tools)))))

  ;; --------------------------------------------------------------------------
  ;; WIR-31: Deeper 0.70 open-turn compaction ratio & oversized failed-step pruning
  ;; --------------------------------------------------------------------------
  (it "WIR-31: reclaims 70% on open-turn epochs and drops oversized non-latest failed steps without busting earlier KV prefix"
    (let* ((gptel--known-backends nil)
           (gemini (gptel-make-gemini "WireGeminiFailPrune"
                     :models '(gemini-3.1-pro-preview)))
           (anthropic (gptel-make-anthropic "WireAnthFailPrune"
                        :models '(claude-3-7-sonnet-20250219)))
           (openai (gptel-make-openai "WireOpenAIFailPrune"
                     :models '(gpt-4o)))
           (responses (gptel-make-openai-responses "WireRespFailPrune"
                        :models '(gpt-5))))
      ;; 1. Default 0.70 open-turn compaction ratio reclaims ~70% (leaving <= 30%),
      ;;    while nil falls back cleanly to macher-agent-context-compaction-ratio
      (with-temp-buffer
        (let* ((orig-buf (current-buffer))
               (payload (make-string 1800 ?a))
               (mk-ok (lambda (idx)
                        (list
                         (list :role "model"
                               :parts (vector (list :functionCall
                                                    (list :name "sh" :args (list :step idx))
                                                    :id (format "ok_%d" idx)
                                                    :thoughtSignature (format "Sig_%d" idx))))
                         (list :role "user"
                               :parts (vector (list :functionResponse
                                                    (list :name "sh"
                                                          :response (list :content payload))))))))
               (entries (apply #'append
                               (list (list :role "user" :parts (vector (list :text "Deep audit"))))
                               (mapcar mk-ok '(1 2 3 4 5 6))))
               (info (list :buffer orig-buf
                           :backend gemini
                           :model 'gemini-3.1-pro-preview
                           :data (list :contents (vconcat entries))
                           :macher-agent-wire-prefix-len 0
                           :macher-agent-wire-user-len 1
                           :macher-agent-wire-open-evicted-steps 0
                           :macher-agent-wire-open-alert-len 0)))
          (expect macher-agent-wire-open-turn-compaction-ratio :to-equal 0.70)
          (expect macher-agent-wire-failed-step-max-chars :to-equal 4000)
          ;; Horizon = 4000 * 3 = 12000 chars; 6 steps * ~2000 = ~12200 > 12000
          ;; At 0.70 ratio -> target = 3600 chars -> keeps only 1 step (evicts 5)
          (setq-local macher-agent-horizon-max-tokens 4000)
          (let* ((upd70 (macher-agent-wire--prune-open-turn-data orig-buf info))
                 (c70 (plist-get (plist-get upd70 :data) :contents)))
            (expect (plist-get upd70 :macher-agent-wire-open-evicted-steps) :to-equal 5)
            (expect (macher-agent-wire-estimate-chars (append c70 nil))
                    :to-be-less-than 3601))
          ;; Setting open-turn ratio to nil falls back to macher-agent-context-compaction-ratio (0.40 -> target 7200 -> evicts 3)
          (setq-local macher-agent-wire-open-turn-compaction-ratio nil)
          (setq-local macher-agent-context-compaction-ratio 0.40)
          (let* ((upd40 (macher-agent-wire--prune-open-turn-data orig-buf info)))
            (expect (plist-get upd40 :macher-agent-wire-open-evicted-steps) :to-equal 3))))

      ;; 2. Oversized non-latest failed Gemini step is dropped surgically BEFORE front eviction,
      ;;    preserving byte-identical KV prefix before it and keeping latest failed step + small failed step
      (with-temp-buffer
        (let* ((orig-buf (current-buffer))
               (big-script (make-string 5000 ?s))
               (user-entry (list :role "user" :parts (vector (list :text "Run script"))))
               (ok1-m (list :role "model"
                            :parts (vector (list :functionCall (list :name "ptc_execution" :args (list :script "(ok 1)"))
                                                 :id "c1" :thoughtSignature "Sig_OK1"))))
               (ok1-u (list :role "user"
                            :parts (vector (list :functionResponse (list :name "ptc_execution"
                                                                         :response (list :content (make-string 2500 ?k)))))))
               (small-err-m (list :role "model"
                                  :parts (vector (list :functionCall (list :name "ptc_execution" :args (list :script "(bad)"))
                                                       :id "c2" :thoughtSignature "Sig_SMALL"))))
               (small-err-u (list :role "user"
                                  :parts (vector (list :functionResponse (list :name "ptc_execution"
                                                                               :response (list :content "ERROR: short error"))))))
               (big-err-m (list :role "model"
                                :parts (vector (list :functionCall (list :name "ptc_execution" :args (list :script big-script))
                                                     :id "c3" :thoughtSignature "Sig_BIGERR"))))
               (big-err-u (list :role "user"
                                :parts (vector (list :functionResponse (list :name "ptc_execution"
                                                                             :response (list :content "ERROR: Invalid escape char syntax"))))))
               (latest-err-m (list :role "model"
                                   :parts (vector (list :functionCall (list :name "ptc_execution" :args (list :script big-script))
                                                        :id "c4" :thoughtSignature "Sig_LATEST"))))
               (latest-err-u (list :role "user"
                                   :parts (vector (list :functionResponse (list :name "ptc_execution"
                                                                                :response (list :content "ERROR: Void function: write-region"))))))
               (all-vec (vector user-entry ok1-m ok1-u small-err-m small-err-u
                                big-err-m big-err-u latest-err-m latest-err-u))
               (info (list :buffer orig-buf
                           :backend gemini
                           :model 'gemini-3.1-pro-preview
                           :data (list :contents all-vec)
                           :macher-agent-wire-prefix-len 0
                           :macher-agent-wire-user-len 1
                           :macher-agent-wire-open-evicted-steps 0
                           :macher-agent-wire-open-alert-len 0)))
          ;; Total is ~13.3K; budget = 10,500 chars. Dropping big-err (~5.2K) restores ~8.1K <= 10,500
          ;; without needing front eviction!
          (setq-local macher-agent-horizon-max-tokens 3500) ; 10,500 chars
          (let* ((upd (macher-agent-wire--prune-open-turn-data orig-buf info))
                 (new-c (plist-get (plist-get upd :data) :contents)))
            (expect upd :not :to-be nil)
            ;; No front alert was injected (open-evicted-steps stays 0), preserving prefix [0..4] byte-identically!
            (expect (plist-get upd :macher-agent-wire-open-evicted-steps) :to-equal 0)
            (expect (plist-get upd :macher-agent-wire-open-alert-len) :to-equal 0)
            ;; [user, ok1-m, ok1-u, small-err-m, small-err-u, latest-err-m, latest-err-u] = 7 entries
            (expect (length new-c) :to-equal 7)
            (expect (seq-subseq new-c 0 5) :to-equal (seq-subseq all-vec 0 5))
            ;; Latest failed step (c4) and its thoughtSignature stayed 100% intact
            (expect (aref new-c 5) :to-equal latest-err-m)
            (expect (aref new-c 6) :to-equal latest-err-u)
            (expect (macher-agent-wire-estimate-chars (append new-c nil))
                    :to-be-less-than 10501))
          ;; Disabling failed-step pruning (nil) falls through to standard front eviction
          (setq-local macher-agent-wire-failed-step-max-chars nil)
          (let ((upd-no-fail (macher-agent-wire--prune-open-turn-data orig-buf info)))
            (expect (plist-get upd-no-fail :macher-agent-wire-open-evicted-steps)
                    :to-be-greater-than 0))))

      ;; 3. Mixed parallel batch (1 success + 1 error) is NEVER dropped as a failed step;
      ;;    Anthropic :is_error t, OpenAI Chat ERROR:, and OpenAI Responses {"error":...} ARE dropped
      (with-temp-buffer
        (let ((orig-buf (current-buffer))
              (big-arg (make-string 4500 ?q)))
          (setq-local macher-agent-horizon-max-tokens 1500) ; 4,500 chars
          ;; 3a. Mixed parallel Gemini batch (one ok, one error) must NOT be classified as failed
          (let ((mixed-grp
                 (list :entries
                       (list (list :role "model"
                                   :parts (vector (list :functionCall (list :name "a" :args (list :x big-arg)) :id "m1")
                                                  (list :functionCall (list :name "b" :args nil) :id "m2")))
                             (list :role "user"
                                   :parts (vector (list :functionResponse (list :name "a" :response (list :content "ERROR: failed")))
                                                  (list :functionResponse (list :name "b" :response (list :content "SUCCESS: ok"))))))
                       :chars 5000)))
            (expect (macher-agent-wire--failed-tool-step-group-p mixed-grp) :to-be nil))

          ;; 3b. Anthropic :is_error t failed step dropped while preserving earlier ok step
          (let* ((anth-vec
                  (vector
                   (list :role "user" :content (vector (list :type "text" :text "Anth")))
                   (list :role "assistant" :content (vector (list :type "tool_use" :id "a1" :name "sh" :input '(:cmd "ok"))))
                   (list :role "user" :content (vector (list :type "tool_result" :tool_use_id "a1" :content "done")))
                   (list :role "assistant" :content (vector (list :type "tool_use" :id "a2" :name "sh" :input (list :cmd big-arg))))
                   (list :role "user" :content (vector (list :type "tool_result" :tool_use_id "a2" :is_error t :content "boom")))
                   (list :role "assistant" :content (vector (list :type "tool_use" :id "a3" :name "sh" :input '(:cmd "ok2"))))
                   (list :role "user" :content (vector (list :type "tool_result" :tool_use_id "a3" :content "fixed")))))
                 (upd (macher-agent-wire--prune-open-turn-data
                       orig-buf (list :buffer orig-buf :backend anthropic :model 'claude-3-7-sonnet-20250219
                                      :data (list :messages anth-vec)
                                      :macher-agent-wire-prefix-len 0 :macher-agent-wire-user-len 1
                                      :macher-agent-wire-open-evicted-steps 0 :macher-agent-wire-open-alert-len 0)))
                 (res (plist-get (plist-get upd :data) :messages)))
            (expect (plist-get upd :macher-agent-wire-open-evicted-steps) :to-equal 0)
            (expect (length res) :to-equal 5)
            (expect (seq-subseq res 0 3) :to-equal (seq-subseq anth-vec 0 3))
            (expect (plist-get (aref (plist-get (aref res 4) :content) 0) :tool_use_id) :to-equal "a3"))

          ;; 3c. OpenAI Chat ERROR: failed step dropped cleanly with system preserved
          (let* ((oai-vec
                  (vector
                   (list :role "system" :content "Sys")
                   (list :role "user" :content "OAI")
                   (list :role "assistant" :tool_calls (vector (list :id "o1" :type "function" :function (list :name "sh" :arguments big-arg))))
                   (list :role "tool" :tool_call_id "o1" :content "ERROR: syntax error")
                   (list :role "assistant" :tool_calls (vector (list :id "o2" :type "function" :function (list :name "sh" :arguments "{}"))))
                   (list :role "tool" :tool_call_id "o2" :content "ok")))
                 (upd (macher-agent-wire--prune-open-turn-data
                       orig-buf (list :buffer orig-buf :backend openai :model 'gpt-4o
                                      :data (list :messages oai-vec)
                                      :macher-agent-wire-prefix-len 0 :macher-agent-wire-user-len 1
                                      :macher-agent-wire-open-evicted-steps 0 :macher-agent-wire-open-alert-len 0)))
                 (res (plist-get (plist-get upd :data) :messages)))
            (expect (plist-get upd :macher-agent-wire-open-evicted-steps) :to-equal 0)
            (expect (length res) :to-equal 4)
            (expect (mapcar (lambda (m) (plist-get m :role)) (append res nil))
                    :to-equal '("system" "user" "assistant" "tool"))
            (expect (plist-get (aref res 3) :tool_call_id) :to-equal "o2"))

          ;; 3d. OpenAI Responses JSON {"error": ...} failed step dropped cleanly
          (let* ((resp-vec
                  (vector
                   (list :role "user" :content "Resp")
                   (list :type "function_call" :call_id "r1" :name "sh" :arguments big-arg)
                   (list :type "function_call_output" :call_id "r1" :output "{\"error\": \"bad syntax\"}")
                   (list :type "function_call" :call_id "r2" :name "sh" :arguments "{}")
                   (list :type "function_call_output" :call_id "r2" :output "ok")))
                 (upd (macher-agent-wire--prune-open-turn-data
                       orig-buf (list :buffer orig-buf :backend responses :model 'gpt-5
                                      :data (list :input resp-vec)
                                      :macher-agent-wire-prefix-len 0 :macher-agent-wire-user-len 1
                                      :macher-agent-wire-open-evicted-steps 0 :macher-agent-wire-open-alert-len 0)))
                 (res (plist-get (plist-get upd :data) :input)))
            (expect (plist-get upd :macher-agent-wire-open-evicted-steps) :to-equal 0)
            (expect (length res) :to-equal 3)
            (expect (plist-get (aref res 1) :call_id) :to-equal "r2")
            (expect (plist-get (aref res 2) :call_id) :to-equal "r2"))))))

  ;; --------------------------------------------------------------------------
  ;; WIR-32: Prevent head-overflow 1-step amnesia loop in open-turn pruning
  ;; --------------------------------------------------------------------------
  (it "WIR-32: reserves active-turn headroom at turn start, trims committed prefix before cannibalising open steps, and guarantees open-turn working memory"
    (let* ((gptel--known-backends nil)
           (gemini (gptel-make-gemini "WireGeminiNoAmnesia"
                     :models '(gemini-3.1-pro-preview))))
      ;; 1. Mid-turn Phase 1c: when committed prefix + user prompt already exceed max-chars
      ;;    (the exact production amnesia bug), trim oldest committed prefix turns FIRST
      ;;    and preserve 100% of active open-turn tool steps
      (with-temp-buffer
        (let* ((orig-buf (current-buffer))
               (mk-prior (lambda (idx sz)
                           (list
                            (list :role "user" :parts (vector (list :text (format "Prior turn %d" idx))))
                            (list :role "model" :parts (vector (list :text (make-string sz (+ ?a idx))))))))
               (mk-step (lambda (idx sz)
                          (list
                           (list :role "model"
                                 :parts (vector (list :functionCall (list :name "sh" :args (list :step idx))
                                                      :id (format "s_%d" idx)
                                                      :thoughtSignature (format "Sig_%d" idx))))
                           (list :role "user"
                                 :parts (vector (list :functionResponse (list :name "sh"
                                                                              :response (list :content (make-string sz ?k)))))))))
               ;; 3 committed prior turns (~3500ch each = ~10.8K) + 1500ch current user prompt = ~12.3K > 12K horizon!
               (prefix (apply #'append (mapcar (lambda (i) (funcall mk-prior i 3500)) '(1 2 3))))
               (cur-user (list (list :role "user" :parts (vector (list :text (make-string 1500 ?u))))))
               ;; 3 active open-turn tool steps (~600ch each = ~2.1K)
               (open-steps (apply #'append (mapcar (lambda (i) (funcall mk-step i 400)) '(1 2 3))))
               (all (append prefix cur-user open-steps))
               (info (list :buffer orig-buf
                           :backend gemini
                           :model 'gemini-3.1-pro-preview
                           :data (list :contents (vconcat all))
                           :macher-agent-wire-prefix-len (length prefix)
                           :macher-agent-wire-user-len 1
                           :macher-agent-wire-open-evicted-steps 0
                           :macher-agent-wire-open-alert-len 0)))
          (setq-local macher-agent-horizon-max-tokens 4000) ; 12,000 chars
          (let* ((upd (macher-agent-wire--prune-open-turn-data orig-buf info))
                 (new-c (plist-get (plist-get upd :data) :contents))
                 (new-plen (plist-get upd :macher-agent-wire-prefix-len)))
            (expect upd :not :to-be nil)
            ;; Prefix shrank cleanly, while ZERO active open-turn steps were evicted!
            (expect new-plen :to-be-less-than (length prefix))
            (expect (plist-get upd :macher-agent-wire-open-evicted-steps) :to-equal 0)
            ;; All 3 active open-turn tool steps (6 entries) + current user (1 entry) preserved at tail
            (expect (length new-c) :to-equal (+ new-plen 1 6))
            ;; Strict user/model alternation across entire pruned payload
            (dotimes (k (length new-c))
              (expect (plist-get (aref new-c k) :role)
                      :to-equal (if (cl-evenp k) "user" "model")))
            ;; Total is now well below 12,000 so subsequent steps do NOT prune on every call
            (expect (macher-agent-wire-estimate-chars (append new-c nil))
                    :to-be-less-than 12000)
            (expect (macher-agent-wire--prune-open-turn-data orig-buf upd) :to-be nil))))

      ;; 2. Pathological giant user prompt (> max-chars) with empty prefix:
      ;;    open turn MUST still receive guaranteed working memory (~35% of max-chars)
      ;;    instead of evicting down to 1 step on every single tool call!
      (with-temp-buffer
        (let* ((orig-buf (current-buffer))
               (mk-step (lambda (idx sz)
                          (list
                           (list :role "model"
                                 :parts (vector (list :functionCall (list :name "sh" :args (list :step idx))
                                                      :id (format "g_%d" idx)
                                                      :thoughtSignature (format "GSig_%d" idx))))
                           (list :role "user"
                                 :parts (vector (list :functionResponse (list :name "sh"
                                                                              :response (list :content (make-string sz ?m)))))))))
               (giant-user (list (list :role "user" :parts (vector (list :text (make-string 13000 ?g)))))))
          ;; Horizon = 12,000 chars -> guaranteed open-turn budget = 35% * 12,000 = 4,200 chars
          (setq-local macher-agent-horizon-max-tokens 4000)
          ;; With 3 steps (~3,000 chars <= 4,200 open-budget), MUST NOT prune!
          (let* ((steps3 (apply #'append (mapcar (lambda (i) (funcall mk-step i 800)) '(1 2 3))))
                 (info3 (list :buffer orig-buf :backend gemini :model 'gemini-3.1-pro-preview
                              :data (list :contents (vconcat (append giant-user steps3)))
                              :macher-agent-wire-prefix-len 0 :macher-agent-wire-user-len 1
                              :macher-agent-wire-open-evicted-steps 0 :macher-agent-wire-open-alert-len 0)))
            (expect (macher-agent-wire--prune-open-turn-data orig-buf info3) :to-be nil))
          ;; With 6 steps (~6,000 chars > 4,200 open-budget), fires ONCE cleanly,
          ;; and the resulting payload does NOT immediately re-fire!
          (let* ((steps6 (apply #'append (mapcar (lambda (i) (funcall mk-step i 800)) '(1 2 3 4 5 6))))
                 (info6 (list :buffer orig-buf :backend gemini :model 'gemini-3.1-pro-preview
                              :data (list :contents (vconcat (append giant-user steps6)))
                              :macher-agent-wire-prefix-len 0 :macher-agent-wire-user-len 1
                              :macher-agent-wire-open-evicted-steps 0 :macher-agent-wire-open-alert-len 0))
                 (upd6 (macher-agent-wire--prune-open-turn-data orig-buf info6)))
            (expect upd6 :not :to-be nil)
            (expect (plist-get upd6 :macher-agent-wire-open-evicted-steps) :to-be-greater-than 0)
            (expect (macher-agent-wire--prune-open-turn-data orig-buf upd6) :to-be nil))))

      ;; 3. Head-aware open-turn target: when head-chars (~5,000) exceeds (1 - 0.70)*12,000 (3,600),
      ;;    Phase 2 computes target relative to head-chars (5000 + 0.30*7000 = 7100) and retains >1 step!
      (with-temp-buffer
        (let* ((orig-buf (current-buffer))
               (mk-step (lambda (idx)
                          (list
                           (list :role "model"
                                 :parts (vector (list :functionCall (list :name "sh" :args (list :step idx))
                                                      :id (format "h_%d" idx))))
                           (list :role "user"
                                 :parts (vector (list :functionResponse (list :name "sh"
                                                                              :response (list :content (make-string 700 ?h)))))))))
               (user-5k (list (list :role "user" :parts (vector (list :text (make-string 5000 ?p))))))
               (steps9 (apply #'append (mapcar mk-step '(1 2 3 4 5 6 7 8 9))))
               (info (list :buffer orig-buf :backend gemini :model 'gemini-3.1-pro-preview
                           :data (list :contents (vconcat (append user-5k steps9)))
                           :macher-agent-wire-prefix-len 0 :macher-agent-wire-user-len 1
                           :macher-agent-wire-open-evicted-steps 0 :macher-agent-wire-open-alert-len 0)))
          (setq-local macher-agent-horizon-max-tokens 4000) ; 12,000 chars
          (let* ((upd (macher-agent-wire--prune-open-turn-data orig-buf info))
                 (new-c (plist-get (plist-get upd :data) :contents))
                 (evicted (plist-get upd :macher-agent-wire-open-evicted-steps)))
            (expect upd :not :to-be nil)
            ;; Kept at least 2 recent steps (9 - evicted >= 2), not collapsed to 1!
            (expect (- 9 evicted) :to-be-greater-than 1)
            (expect (macher-agent-wire-estimate-chars (append new-c nil))
                    :to-be-less-than 7500))))

      ;; 4. Turn-start incoming-prompt accounting in on-prepare-prompt: on real horizons (>= 10,000 chars),
      ;;    committed history (~11,400ch < 12,000) plus a large incoming prompt (1,200ch -> 12,600 > 12,000)
      ;;    triggers inter-turn horizon advancement BEFORE Turn 4 begins so head never overflows max-chars
      (macher-agent-test-with-git-workspace (_root ctx _owner-buf nil)
        (let ((chat-buf (generate-new-buffer "*wir32-reserve*")))
          (unwind-protect
              (with-current-buffer chat-buf
                (setq-local default-directory (macher-agent-context-project-root ctx))
                (markdown-mode)
                (gptel-mode 1)
                (macher-agent-mode 1)
                (setq-local gptel-backend gemini)
                (setq-local gptel-model 'gemini-3.1-pro-preview)
                (setq-local macher-agent-wire-backend gemini)
                (setq-local macher-agent-horizon-max-tokens 4000) ; 12,000 chars (>= 10,000)
                (let ((wbuf (macher-agent-wire-buffer-for chat-buf t)))
                  ;; Commit 3 turns totaling ~11,400 chars (< 12,000 raw, but > 12,000 - 1,200 = 10,800!)
                  (dotimes (i 3)
                    (let* ((tid (1+ i))
                           (u-txt (format "### Turn %d prompt\n" tid))
                           (r-txt (concat (make-string 3650 (+ ?a i)) "\n"))
                           (ubeg (point))
                           (_ (insert u-txt))
                           (uend (point))
                           (rbeg (point))
                           (_ (insert r-txt))
                           (rend (point))
                           (ubm (copy-marker ubeg))
                           (uem (copy-marker uend))
                           (rbm (copy-marker rbeg))
                           (rem (copy-marker rend))
                           (u-ent (list (list :role "user" :parts (vector (list :text u-txt)))))
                           (f-ent (list (list :role "model" :parts (vector (list :text r-txt))))))
                      (put-text-property rbeg rend 'gptel 'response)
                      (with-current-buffer wbuf
                        (goto-char (point-max))
                        (let ((sb (point)))
                          (insert u-txt)
                          (macher-agent-wire-annotate-shadow-span
                           wbuf sb (point)
                           (list 'macher-agent-turn-id tid
                                 'macher-agent-span-kind 'user-prompt
                                 'macher-agent-wire-entries u-ent
                                 'macher-agent-wire-backend-type 'gptel-gemini
                                 'macher-agent-wire-chars (macher-agent-wire-estimate-chars u-ent)
                                 'macher-agent-orig-beg ubm 'macher-agent-orig-end uem
                                 'macher-agent-orig-nonempty t
                                 'macher-agent-norm-hash (macher-agent-wire-norm-hash chat-buf ubm uem))))
                        (let ((sb (point)))
                          (insert r-txt)
                          (macher-agent-wire-annotate-shadow-span
                           wbuf sb (point)
                           (list 'macher-agent-turn-id tid
                                 'macher-agent-span-kind 'model-final
                                 'macher-agent-wire-entries f-ent
                                 'macher-agent-wire-backend-type 'gptel-gemini
                                 'macher-agent-wire-chars (macher-agent-wire-estimate-chars f-ent)
                                 'macher-agent-orig-beg rbm 'macher-agent-orig-end rem
                                 'macher-agent-orig-nonempty t
                                 'macher-agent-norm-hash (macher-agent-wire-norm-hash chat-buf rbm rem)))))))
                  (setq-local macher-agent-wire-turn-counter 3)
                  ;; Now send Turn 4 with a 1,200-char incoming prompt
                  (goto-char (point-max))
                  (insert "### " (make-string 1200 ?q) "\n\n")
                  (goto-char (point-max))
                  (let* ((dry-fsm (gptel-request nil :dry-run t :stream t
                                                 :transforms gptel-prompt-transform-functions))
                         (dry-c (plist-get (plist-get (gptel-fsm-info dry-fsm) :data) :contents))
                         (dry-chars (macher-agent-wire-estimate-chars (append dry-c nil))))
                    ;; Inter-turn horizon must have advanced before Turn 4 even began,
                    ;; keeping Turn 4's starting payload well below 12,000 chars!
                    (expect macher-agent-wire-horizon-turn-id :not :to-be nil)
                    (expect dry-chars :to-be-less-than 10000))))
            (when (buffer-live-p chat-buf) (kill-buffer chat-buf)))))))
)

(provide 'test-wire)
;;; test-wire.el ends here
