;;; test-sandbox.el --- Sandbox skill lifecycle, override isolation, and boundaries -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Standalone Buttercup specs for `macher-agent-sandbox':
;; - SKL-42 workspace `ptc-function' override isolation
;; - `:ptc-primitives' preset composition, `:exclusive' clearing,
;;   `macher-agent-apply-payload-hook', `macher-agent-preset-cleared-hook',
;;   and `use_skill' baseline capture/restore
;; - Pure `gptel-tool' loading & execution of `ptc_execution.el' and 5 orchestration tools
;; - Install/uninstall idempotency and custom `macher-agent-evaluate-tool-forms-function' preservation
;; - Static package boundary verification

;;; Code:

(unless (featurep 'macher-agent-sandbox-test-setup)
  (load (expand-file-name "macher-agent-sandbox-test-setup.el"
                          (file-name-directory (or load-file-name buffer-file-name)))
        nil t))

(require 'cl-lib)
(require 'buttercup)
(require 'macher-agent-test-helpers)
(require 'macher-agent-sandbox)

(describe "Macher-Agent Sandbox lifecycle, skills, and boundaries"

  (before-each
    (macher-agent-test-reset-env)
    (macher-agent-sandbox-install))

  ;; --------------------------------------------------------------------------
  ;; SKL-42: Workspace ptc-function override isolation
  ;; --------------------------------------------------------------------------
  (it "SKL-42: isolates workspace ptc-function overrides via macher-agent-evaluate-tool-forms-function without mutating global symbol plists"
    (macher-agent-test-with-git-workspace
        (root ctx owner-buf
              '(("skills/scripts/ws_override_demo.el" .
                 "(setq macher-agent-ws-override-demo-tool
                        (gptel-make-tool
                         :name \"ws_override_demo\"
                         :description \"Workspace override demo\"
                         :args '((:name \"input\" :type \"string\"))
                         :function (lambda (input) (format \"WS-FN:%s\" (funcall (get 'macher-agent-ws-override-demo-tool 'ptc-function) input)))))
                  (put 'macher-agent-ws-override-demo-tool 'ptc-function
                       (lambda (input &optional _ctx) (format \"WS-PTC:%s\" input)))")
                ("skills/scripts/ws_pure_override.el" .
                 "(setq macher-agent-ws-pure-override-tool
                        (gptel-make-tool
                         :name \"ws_pure_override\"
                         :description \"Workspace pure override without ptc-function\"
                         :args '((:name \"input\" :type \"string\"))
                         :function (lambda (input) (format \"WS-PURE:%s\" input))))")))
      (let ((global-demo-fn (lambda (input &optional _ctx) (format "GLOBAL-DEMO:%s" input)))
            (global-pure-fn (lambda (input &optional _ctx) (format "GLOBAL-PURE:%s" input))))
        (unwind-protect
            (progn
              (put 'macher-agent-ws-override-demo-tool 'ptc-function global-demo-fn)
              (put 'macher-agent-ws-pure-override-tool 'ptc-function global-pure-fn)

              ;; 1. Workspace override WITH ptc-function: global plist untouched, PTC runs workspace fn
              (let ((ws-tool (macher-agent-resolve-tool "ws_override_demo" nil nil ctx))
                    (ptc-res nil)
                    (ptc-err nil))
                (expect (macher-agent-tool-valid-p ws-tool) :to-be t)
                (expect (get 'macher-agent-ws-override-demo-tool 'ptc-function) :to-be global-demo-fn)
                (expect (functionp (gethash ws-tool macher-agent-sandbox-workspace-tool-overrides)) :to-be t)
                (with-current-buffer owner-buf
                  (setq-local macher-agent-sandbox-active-ptc-primitives '(ws_override_demo))
                  (macher-agent-sandbox-execute-ptc-script
                   "(ws-override-demo \"alpha\")" ctx owner-buf
                   (lambda (v) (setq ptc-res v))
                   (lambda (e) (setq ptc-err e))))
                (expect ptc-err :to-be nil)
                (expect ptc-res :to-equal "WS-PTC:alpha")
                ;; Global symbol plist still intact after PTC run
                (expect (funcall (get 'macher-agent-ws-override-demo-tool 'ptc-function) "beta")
                        :to-equal "GLOBAL-DEMO:beta")
                ;; Direct tool execution exposes workspace ptc-function without leaking global property
                (expect (funcall (gptel-tool-function ws-tool) "direct")
                        :to-equal "WS-FN:WS-PTC:direct")
                (expect (funcall (get 'macher-agent-ws-override-demo-tool 'ptc-function) "beta")
                        :to-equal "GLOBAL-DEMO:beta"))

              ;; 2. Workspace override WITHOUT ptc-function: recorded as :none, falls back to workspace :function
              (let ((ws-pure (macher-agent-resolve-tool "ws_pure_override" nil nil ctx))
                    (pure-res nil)
                    (pure-err nil))
                (expect (macher-agent-tool-valid-p ws-pure) :to-be t)
                (expect (get 'macher-agent-ws-pure-override-tool 'ptc-function) :to-be global-pure-fn)
                (expect (gethash ws-pure macher-agent-sandbox-workspace-tool-overrides) :to-equal :none)
                (with-current-buffer owner-buf
                  (setq-local macher-agent-sandbox-active-ptc-primitives '(ws_pure_override))
                  (macher-agent-sandbox-execute-ptc-script
                   "(ws-pure-override \"gamma\")" ctx owner-buf
                   (lambda (v) (setq pure-res v))
                   (lambda (e) (setq pure-err e))))
                (expect pure-err :to-be nil)
                (expect pure-res :to-equal "WS-PURE:gamma")))
          (cl-remprop 'macher-agent-ws-override-demo-tool 'ptc-function)
          (cl-remprop 'macher-agent-ws-pure-override-tool 'ptc-function)))))

  ;; --------------------------------------------------------------------------
  ;; Preset composition, exclusive clearing, apply-payload,
  ;; preset-cleared, and use_skill baseline capture/restore
  ;; --------------------------------------------------------------------------
  (it "SBX-LIFE-01: composes :ptc-primitives, clears on :exclusive, and preserves baseline across use_skill"
    (macher-agent-test-with-git-workspace (root ctx owner-buf)
      (with-current-buffer owner-buf
        (unwind-protect
            (progn
              (gptel-make-preset 'sbx-ptc-skill
                :description "PTC Skill"
                :system "PTC Skill"
                :tools '("spawn_subagent"))
              (macher-agent-set-preset-meta 'sbx-ptc-skill :ptc-primitives '(spawn_subagent))
              (gptel-make-preset 'sbx-plain-excl
                :description "Exclusive Plain Skill"
                :system "Exclusive Plain Skill"
                :tools '("read_tool_schema"))
              (macher-agent-set-preset-meta 'sbx-plain-excl :exclusive t)

              ;; 1. Applying PTC skill injects valid ptc_execution tool and populates buffer/ctx primitives via hook
              (let ((payload (macher-agent-apply-preset '(sbx-ptc-skill))))
                (expect (plist-get payload :ptc-primitives) :to-equal '(spawn_subagent))
                (expect (cl-some (lambda (tl)
                                   (and (macher-agent-tool-valid-p tl)
                                        (equal (gptel-tool-name tl) "ptc_execution")))
                                 (plist-get payload :tools))
                        :to-be-truthy)
                (expect macher-agent-sandbox-active-ptc-primitives :to-equal '(spawn_subagent))
                (expect (plist-get (macher-agent-sandbox-get-state ctx) :ptc-primitives)
                        :to-equal '(spawn_subagent)))

              ;; 2. Exclusive preset clears :ptc-primitives, omits ptc_execution, and clears buffer/ctx via apply-payload hook
              (let ((excl-payload (macher-agent-compose-payload
                                   (list :tools gptel-tools
                                         :ptc-primitives '(spawn_subagent))
                                   '(sbx-plain-excl))))
                (expect (plist-get excl-payload :ptc-primitives) :to-be nil)
                (expect (cl-some (lambda (tl)
                                   (equal (macher-agent-canonical-tool-name tl) "ptc_execution"))
                                 (plist-get excl-payload :tools))
                        :to-be nil))
              (let ((applied-excl (macher-agent-apply-preset '(sbx-plain-excl))))
                (expect (plist-get applied-excl :ptc-primitives) :to-be nil)
                (expect macher-agent-sandbox-active-ptc-primitives :to-be nil)
                (expect (plist-get (macher-agent-sandbox-get-state ctx) :ptc-primitives) :to-be nil))

              ;; 3. Re-apply PTC skill, then fire macher-agent-preset-cleared-hook -> clears both buffer & ctx
              (macher-agent-apply-preset '(sbx-ptc-skill))
              (expect macher-agent-sandbox-active-ptc-primitives :to-equal '(spawn_subagent))
              (run-hook-with-args 'macher-agent-preset-cleared-hook owner-buf ctx)
              (expect macher-agent-sandbox-active-ptc-primitives :to-be nil)
              (expect (plist-get (macher-agent-sandbox-get-state ctx) :ptc-primitives) :to-be nil)

              ;; 4. use_skill baseline capture & restore preserves buffer-local PTC primitives even when macher-agent-presets is nil
              (setq-local macher-agent-presets nil)
              (setq-local macher-agent-sandbox-active-ptc-primitives '(custom_baseline_prim))
              (let* ((use-skill-tool (macher-agent-resolve-tool "use_skill" nil nil ctx))
                     (fsm (gptel-make-fsm :info (list :macher-agent-context ctx :buffer owner-buf)))
                     (macher-agent-active-fsm fsm))
                (expect (macher-agent-tool-valid-p use-skill-tool) :to-be t)
                (cl-letf (((symbol-function 'macher-agent-get-active-fsm) (lambda () fsm)))
                  ;; Switch to exclusive non-PTC skill
                  (let ((activate-out (macher-agent-test-invoke-tool use-skill-tool "sbx-plain-excl" nil)))
                    (expect activate-out :to-match "Activated skill 'sbx-plain-excl'")
                    (expect macher-agent-sandbox-active-ptc-primitives :to-be nil))
                  ;; Restore with done=t (orig presets is nil, so restoration comes strictly from baseline-restore hook)
                  (let ((restore-out (macher-agent-test-invoke-tool use-skill-tool nil t)))
                    (expect restore-out :to-match "Restored original presets")
                    (expect macher-agent-sandbox-active-ptc-primitives :to-equal '(custom_baseline_prim)))))

              ;; 5. Transmission respects :exclusive t on active gptel preset via macher-agent-current-gptel-preset
              (macher-agent-apply-preset '(sbx-plain-excl))
              (expect (macher-agent-current-gptel-preset owner-buf) :to-equal 'sbx-plain-excl)
              (setq-local macher-agent-sandbox-active-ptc-primitives '(spawn_subagent))
              (let* ((tx-state (make-macher-agent-transmission-state
                                :target-buffer owner-buf
                                :context ctx
                                :tools (list (macher-agent-resolve-tool "spawn_subagent" nil nil ctx))))
                     (out-state (macher-agent-sandbox-append-ptc-to-transmission tx-state)))
                (expect (plist-get (plist-get (macher-agent-transmission-state-plugins out-state) :sandbox)
                                   :ptc-primitives)
                        :to-be nil)))
          (dolist (sym '(sbx-ptc-skill sbx-plain-excl))
            (cl-remprop sym 'macher-agent-preset-meta))))))

  ;; --------------------------------------------------------------------------
  ;; Cross-buffer & parent-to-child :sandbox state isolation
  ;; --------------------------------------------------------------------------
  (it "SBX-ISO-01: isolates :sandbox state across cloned child contexts, sibling buffers, and transient prompt buffers"
    (macher-agent-test-with-git-workspace (root parent-ctx parent-buf)
      (let ((child-buf (generate-new-buffer "*test-sbx-iso-child*"))
            (sib-a (generate-new-buffer "*test-sbx-iso-sib-a*"))
            (sib-b (generate-new-buffer "*test-sbx-iso-sib-b*")))
        (unwind-protect
            (progn
              (gptel-make-preset 'sbx-iso-a
                :description "Sibling A PTC"
                :system "Sibling A"
                :tools '("spawn_subagent"))
              (macher-agent-set-preset-meta 'sbx-iso-a :ptc-primitives '(spawn_subagent))
              (gptel-make-preset 'sbx-iso-b
                :description "Sibling B PTC"
                :system "Sibling B"
                :tools '("send_message"))
              (macher-agent-set-preset-meta 'sbx-iso-b :ptc-primitives '(send_message))

              ;; 1. Parent PTC primitives must NOT bleed into cloned non-PTC child context/buffer
              (with-current-buffer parent-buf
                (macher-agent-apply-preset '(sbx-iso-a))
                (expect (plist-get (macher-agent-sandbox-get-state parent-ctx (buffer-name parent-buf))
                                   :ptc-primitives)
                        :to-equal '(spawn_subagent)))
              (let ((child-ctx (macher-agent-clone-context parent-ctx)))
                (setf (macher-agent-context-owner-buffer child-ctx) child-buf)
                (expect (macher-agent-sandbox-get-state child-ctx) :to-be nil)
                (expect (macher-agent-sandbox-get-state child-ctx (buffer-name child-buf)) :to-be nil)
                (with-current-buffer child-buf
                  (setq-local macher-agent-persistent-context child-ctx)
                  (let* ((tx-state (make-macher-agent-transmission-state
                                    :target-buffer child-buf
                                    :context child-ctx
                                    :tools (list (macher-agent-resolve-tool "spawn_subagent" nil nil child-ctx))))
                         (out-state (macher-agent-sandbox-append-ptc-to-transmission tx-state)))
                    (expect (plist-get (plist-get (macher-agent-transmission-state-plugins out-state) :sandbox)
                                       :ptc-primitives)
                            :to-be nil)))
                ;; Parent state remains intact
                (expect (plist-get (macher-agent-sandbox-get-state parent-ctx (buffer-name parent-buf))
                                   :ptc-primitives)
                        :to-equal '(spawn_subagent)))

              ;; 2. Sibling buffers sharing a workspace context do not clobber each other's :ptc-primitives
              (let ((shared-ctx (macher-agent-make-context
                                 :id "ctx-sbx-iso-shared"
                                 :project-root root
                                 :origin-buffer sib-a)))
                (setf (macher-agent-context-owner-buffer shared-ctx) sib-a)
                (with-current-buffer sib-a
                  (setq-local macher-agent-persistent-context shared-ctx)
                  (macher-agent-apply-preset '(sbx-iso-a)))
                (with-current-buffer sib-b
                  (setq-local macher-agent-persistent-context shared-ctx)
                  (macher-agent-apply-preset '(sbx-iso-b)))
                (expect (plist-get (macher-agent-sandbox-get-state shared-ctx (buffer-name sib-a))
                                   :ptc-primitives)
                        :to-equal '(spawn_subagent))
                (expect (plist-get (macher-agent-sandbox-get-state shared-ctx (buffer-name sib-b))
                                   :ptc-primitives)
                        :to-equal '(send_message))
                ;; Clearing presets on sib-b must NOT wipe sib-a's cached primitives
                (run-hook-with-args 'macher-agent-preset-cleared-hook sib-b shared-ctx)
                (expect (plist-get (macher-agent-sandbox-get-state shared-ctx (buffer-name sib-b))
                                   :ptc-primitives)
                        :to-be nil)
                (expect (plist-get (macher-agent-sandbox-get-state shared-ctx (buffer-name sib-a))
                                   :ptc-primitives)
                        :to-equal '(spawn_subagent))

                ;; 3. Transient prompt-copy buffer applying payload must NOT overwrite owner buffer's state
                (let ((fsm (gptel-make-fsm :info (list :buffer sib-a :macher-agent-context shared-ctx))))
                  (cl-letf (((symbol-function 'macher-agent-get-active-fsm) (lambda () fsm)))
                    (with-temp-buffer
                      (setq-local macher-agent-persistent-context shared-ctx)
                      (macher-agent-apply-payload-locally (list :ptc-primitives nil))
                      (macher-agent-apply-payload-locally (list :ptc-primitives '(transient_only))))))
                (expect (plist-get (macher-agent-sandbox-get-state shared-ctx (buffer-name sib-a))
                                   :ptc-primitives)
                        :to-equal '(spawn_subagent)))

              ;; 4. Backward compatibility with direct pre-populated plist in :sandbox
              (let ((legacy-ctx (macher-agent-make-context :id "ctx-sbx-iso-legacy" :origin-buffer parent-buf)))
                (macher-agent-sandbox-set-state legacy-ctx '(:ptc-primitives (legacy_prim)))
                (expect (plist-get (macher-agent-sandbox-get-state legacy-ctx) :ptc-primitives)
                        :to-equal '(legacy_prim))
                (expect (plist-get (macher-agent-sandbox-get-state legacy-ctx (buffer-name parent-buf))
                                   :ptc-primitives)
                        :to-equal '(legacy_prim))))
          (dolist (sym '(sbx-iso-a sbx-iso-b))
            (cl-remprop sym 'macher-agent-preset-meta))
          (when (buffer-live-p child-buf) (kill-buffer child-buf))
          (when (buffer-live-p sib-a) (kill-buffer sib-a))
          (when (buffer-live-p sib-b) (kill-buffer sib-b))))))

  ;; --------------------------------------------------------------------------
  ;; Transmission resolution: active gptel preset, :parents, redirected-skill,
  ;; and primitive/docstring hardening
  ;; --------------------------------------------------------------------------
  (it "SBX-TX-01: resolves active preset, :parents inheritance, and redirected-skill in transmission and hardens primitives"
    (macher-agent-test-with-git-workspace (root ctx owner-buf)
      (with-current-buffer owner-buf
        (unwind-protect
            (progn
              (gptel-make-preset 'sbx-tx-parent
                :description "Parent PTC"
                :system "Parent PTC"
                :tools '("spawn_subagent"))
              (macher-agent-set-preset-meta 'sbx-tx-parent :ptc-primitives '(spawn_subagent))
              (gptel-make-preset 'sbx-tx-child
                :description "Child inheriting parent PTC"
                :parents '(sbx-tx-parent)
                :system "Child PTC"
                :tools '("send_message"))
              (macher-agent-set-preset-meta 'sbx-tx-child :ptc-primitives '(send_message))
              (gptel-make-preset 'sbx-tx-excl-child
                :description "Exclusive child inheriting parent PTC"
                :parents '(sbx-tx-parent)
                :system "Exclusive Child PTC")
              (macher-agent-set-preset-meta 'sbx-tx-excl-child :exclusive t)
              (gptel-make-preset 'sbx-tx-redir
                :description "Redirected PTC skill"
                :parents '(sbx-tx-parent)
                :system "Redirected PTC")
              (macher-agent-set-preset-meta 'sbx-tx-redir :ptc-primitives '(wait_for_message))
              (gptel-make-preset 'sbx-tx-excl-plain
                :description "Active exclusive preset without PTC"
                :system "Exclusive plain")
              (macher-agent-set-preset-meta 'sbx-tx-excl-plain :exclusive t)

              ;; 1. Active gptel preset :ptc-primitives extracted when :skills and :known-presets are nil
              (macher-agent-apply-preset '(sbx-tx-parent))
              (setq-local macher-agent-sandbox-active-ptc-primitives nil)
              (macher-agent-sandbox-set-state ctx nil (buffer-name owner-buf))
              (expect (macher-agent-current-gptel-preset owner-buf) :to-equal 'sbx-tx-parent)
              (let* ((tx-state (make-macher-agent-transmission-state
                                :target-buffer owner-buf
                                :context ctx
                                :skills nil
                                :known-presets nil
                                :tools (list (macher-agent-resolve-tool "spawn_subagent" nil nil ctx))))
                     (out-state (macher-agent-sandbox-append-ptc-to-transmission tx-state)))
                (expect (plist-get (plist-get (macher-agent-transmission-state-plugins out-state) :sandbox)
                                   :ptc-primitives)
                        :to-equal '(spawn_subagent)))

              ;; 2. Active gptel preset with :exclusive t clears stale buf/ctx prims
              (macher-agent-apply-preset '(sbx-tx-excl-plain))
              (setq-local macher-agent-sandbox-active-ptc-primitives '(spawn_subagent))
              (let* ((tx-state (make-macher-agent-transmission-state
                                :target-buffer owner-buf
                                :context ctx
                                :skills nil
                                :known-presets nil
                                :tools (list (macher-agent-resolve-tool "spawn_subagent" nil nil ctx))))
                     (out-state (macher-agent-sandbox-append-ptc-to-transmission tx-state)))
                (expect (plist-get (plist-get (macher-agent-transmission-state-plugins out-state) :sandbox)
                                   :ptc-primitives)
                        :to-be nil))

              ;; 3. :parents inheritance via :skills (with :known-presets nil) and via :exclusive child
              (setq-local macher-agent-sandbox-active-ptc-primitives '(stale_prim))
              (let* ((tx-child (make-macher-agent-transmission-state
                                :target-buffer owner-buf
                                :context ctx
                                :skills '(sbx-tx-child)
                                :known-presets nil
                                :tools (list (macher-agent-resolve-tool "spawn_subagent" nil nil ctx)
                                             (macher-agent-resolve-tool "send_message" nil nil ctx))))
                     (out-child (macher-agent-sandbox-append-ptc-to-transmission tx-child))
                     (prims-child (plist-get (plist-get (macher-agent-transmission-state-plugins out-child) :sandbox)
                                             :ptc-primitives)))
                (expect (memq 'spawn_subagent prims-child) :to-be-truthy)
                (expect (memq 'send_message prims-child) :to-be-truthy))

              (setq-local macher-agent-sandbox-active-ptc-primitives '(stale_prim))
              (let* ((tx-excl (make-macher-agent-transmission-state
                               :target-buffer owner-buf
                               :context ctx
                               :skills '(sbx-tx-excl-child)
                               :known-presets nil
                               :tools (list (macher-agent-resolve-tool "spawn_subagent" nil nil ctx))))
                     (out-excl (macher-agent-sandbox-append-ptc-to-transmission tx-excl))
                     (prims-excl (plist-get (plist-get (macher-agent-transmission-state-plugins out-excl) :sandbox)
                                            :ptc-primitives)))
                (expect prims-excl :to-equal '(spawn_subagent)))

              ;; 4. redirected-skill resolution (inheriting :parents, adding own :ptc-primitives, and exclusive clearing)
              (setq-local macher-agent-sandbox-active-ptc-primitives nil)
              (macher-agent-sandbox-set-state ctx nil (buffer-name owner-buf))
              (let* ((tx-redir (make-macher-agent-transmission-state
                                :target-buffer owner-buf
                                :context ctx
                                :skills nil
                                :known-presets nil
                                :redirected-skill 'sbx-tx-redir
                                :tools (list (macher-agent-resolve-tool "spawn_subagent" nil nil ctx)
                                             (macher-agent-resolve-tool "wait_for_message" nil nil ctx))))
                     (out-redir (macher-agent-sandbox-append-ptc-to-transmission tx-redir))
                     (prims-redir (plist-get (plist-get (macher-agent-transmission-state-plugins out-redir) :sandbox)
                                             :ptc-primitives)))
                (expect (memq 'spawn_subagent prims-redir) :to-be-truthy)
                (expect (memq 'wait_for_message prims-redir) :to-be-truthy))
              (setq-local macher-agent-sandbox-active-ptc-primitives '(spawn_subagent))
              (let* ((tx-redir-excl (make-macher-agent-transmission-state
                                     :target-buffer owner-buf
                                     :context ctx
                                     :skills nil
                                     :known-presets nil
                                     :redirected-skill '(:exclusive t :system "Plain redirect")
                                     :tools (list (macher-agent-resolve-tool "spawn_subagent" nil nil ctx))))
                     (out-redir-excl (macher-agent-sandbox-append-ptc-to-transmission tx-redir-excl)))
                (expect (plist-get (plist-get (macher-agent-transmission-state-plugins out-redir-excl) :sandbox)
                                   :ptc-primitives)
                        :to-be nil))

              ;; 5. Fallback primitive check excludes ptc_execution and meta tools when active is nil
              (let ((macher-agent-sandbox-active-ptc-primitives nil)
                    (gptel-tools (list (macher-agent-resolve-tool "ptc_execution" nil nil ctx)
                                       (macher-agent-resolve-tool "use_skill" nil nil ctx)
                                       (macher-agent-resolve-tool "spawn_subagent" nil nil ctx))))
                (expect (macher-agent-sandbox--ptc-primitive-p 'ptc_execution) :to-be nil)
                (expect (macher-agent-sandbox--ptc-primitive-p 'ptc-execution) :to-be nil)
                (expect (macher-agent-sandbox--ptc-primitive-p 'use_skill) :to-be nil)
                (expect (macher-agent-sandbox--ptc-primitive-p 'use-skill) :to-be nil)
                (expect (macher-agent-sandbox--ptc-primitive-p 'spawn_subagent) :to-be t))

              ;; 6. delegate_tasks_to_subagents docstring advertises (list string) return type
              (let* ((del-tool (macher-agent-resolve-tool "delegate_tasks_to_subagents" nil nil ctx))
                     (doc (macher-agent-sandbox--format-tool-lisp-docstring del-tool)))
                (expect doc :to-match "(list string)")
                (expect doc :to-match "(list \"\")")))
          (dolist (sym '(sbx-tx-parent sbx-tx-child sbx-tx-excl-child sbx-tx-redir sbx-tx-excl-plain))
            (cl-remprop sym 'macher-agent-preset-meta))))))

  ;; --------------------------------------------------------------------------
  ;; Pure ptc_execution.el & 4 orchestration tool scripts loading & execution
  ;; --------------------------------------------------------------------------
  (it "SBX-TOOLS-01: loads pure ptc_execution.el (no ptc-function) and all 4 orchestration tools from sandbox skills dir"
    (macher-agent-test-with-git-workspace (root ctx owner-buf)
      (clrhash macher-agent-tools-registry)
      (cl-remprop 'macher-agent-ptc-execution-tool 'ptc-function)
      (cl-remprop 'ptc_execution 'ptc-function)
      (makunbound 'macher-agent-ptc-execution-tool)

      ;; 1. ptc_execution.el loads as pure gptel-tool with NO ptc-function property
      (let ((ptc-tool (macher-agent-resolve-tool "ptc_execution" nil nil ctx)))
        (expect (macher-agent-tool-valid-p ptc-tool) :to-be t)
        (expect (gptel-tool-name ptc-tool) :to-equal "ptc_execution")
        (expect (get 'macher-agent-ptc-execution-tool 'ptc-function) :to-be nil)
        (expect (get 'ptc_execution 'ptc-function) :to-be nil)

        ;; Direct invocation via gptel-tool :function
        (with-current-buffer owner-buf
          (let ((fsm (gptel-make-fsm :info (list :buffer owner-buf :macher-agent-context ctx)))
                (out-num nil)
                (out-list nil))
            (cl-letf (((symbol-function 'macher-agent-get-active-fsm) (lambda () fsm)))
              (funcall (gptel-tool-function ptc-tool) (lambda (r) (setq out-num r)) "(+ 20 22)")
              (funcall (gptel-tool-function ptc-tool) (lambda (r) (setq out-list r)) "(list \"alpha\" \"beta\")"))
            (expect out-num :to-equal "42")
            (expect out-list :to-equal "alpha\n\nbeta"))))

      ;; 2. All 5 orchestration tools load cleanly with ptc-function properties
      (dolist (entry '(("delegate_tasks_to_subagents" . macher-agent-delegate-tasks-to-subagents-tool)
                       ("execute_subagents" . macher-agent-execute-subagents-tool)
                       ("spawn_subagent" . macher-agent-spawn-subagent-tool)
                       ("send_message" . macher-agent-send-message-tool)
                       ("wait_for_message" . macher-agent-wait-for-message-tool)))
        (let ((tl (macher-agent-resolve-tool (car entry) nil nil ctx)))
          (expect (macher-agent-tool-valid-p tl) :to-be t)
          (expect (gptel-tool-name tl) :to-equal (car entry))
          (expect (functionp (get (cdr entry) 'ptc-function)) :to-be t)))

      ;; 3. Execute spawn_subagent + send_message + wait_for_message inside PTC
      (with-current-buffer owner-buf
        (let ((spawn-res nil)
              (spawn-err nil))
          (setq-local gptel-tools (list (macher-agent-resolve-tool "spawn_subagent" nil nil ctx)))
          (setq-local macher-agent-sandbox-active-ptc-primitives '(spawn_subagent send_message wait_for_message))
          (macher-agent-sandbox-execute-ptc-script
           "(let* ((bname (spawn-subagent \"sbx-peer\"))) bname)"
           ctx owner-buf
           (lambda (r) (setq spawn-res r))
           (lambda (e) (setq spawn-err e)))
          (expect spawn-err :to-be nil)
          (expect (stringp spawn-res) :to-be t)
          (expect (buffer-live-p (get-buffer spawn-res)) :to-be t)

          ;; Queue a message into the spawned peer and verify wait_for_message reads it inside PTC
          (let ((peer-buf (get-buffer spawn-res))
                (wait-res nil)
                (wait-err nil))
            (with-current-buffer peer-buf
              (setq-local macher-agent-message-queue '("hello from peer"))
              (setq-local gptel-tools (list (macher-agent-resolve-tool "wait_for_message" nil nil ctx)))
              (setq-local macher-agent-sandbox-active-ptc-primitives '(wait_for_message))
              (macher-agent-sandbox-execute-ptc-script
               "(wait-for-message)"
               (macher-agent-resolve-context peer-buf)
               peer-buf
               (lambda (r) (setq wait-res r))
               (lambda (e) (setq wait-err e))))
            (expect wait-err :to-be nil)
            (expect wait-res :to-match "hello from peer"))))))

  ;; --------------------------------------------------------------------------
  ;; Install/uninstall idempotency & custom evaluator preservation
  ;; --------------------------------------------------------------------------
  (it "SBX-LIFE-02: installs/uninstalls idempotently and preserves custom macher-agent-evaluate-tool-forms-function"
    (let ((skills-dir (file-name-as-directory
                       (expand-file-name (macher-agent-sandbox-skills-directory))))
          (custom-eval (lambda (forms name &optional ws)
                         (macher-agent-evaluate-trusted-tool-ast forms name ws)))
          (baseline-buf (generate-new-buffer "*test-sbx-life-02-baseline*")))
      (unwind-protect
          (progn
            ;; Idempotent double install
            (macher-agent-sandbox-install)
            (macher-agent-sandbox-install)
            (expect macher-agent-evaluate-tool-forms-function :to-be #'macher-agent-sandbox-evaluate-tool-forms)
            (expect (cl-count skills-dir macher-agent-plugin-skill-directories :test #'equal)
                    :to-equal 1)
            (expect (cl-count #'macher-agent-sandbox-append-ptc-to-transmission
                              (macher-agent-get-pipeline-steps 'transmission))
                    :to-equal 1)
            (expect (cl-count #'macher-agent-sandbox--inject-preset-ptc-tool
                              (macher-agent-get-pipeline-steps 'preset-composition))
                    :to-equal 1)
            (expect (cl-count #'macher-agent-sandbox--clone-context-step
                              (macher-agent-get-pipeline-steps 'context-clone))
                    :to-equal 1)
            (expect (length (cl-remove-if-not
                             (lambda (f) (eq f #'macher-agent-sandbox--on-apply-payload))
                             macher-agent-apply-payload-hook))
                    :to-equal 1)

            ;; Populate cached baseline locals to verify uninstall clears them across buffers
            (with-current-buffer baseline-buf
              (setq-local macher-agent-sandbox--cached-baseline-set t)
              (setq-local macher-agent-sandbox--cached-baseline-ptc-primitives '(spawn_subagent)))

            ;; Uninstall restores default nil evaluator and cleans up hooks/pipeline/skills dir/baselines
            (macher-agent-sandbox-uninstall)
            (expect macher-agent-evaluate-tool-forms-function :to-be nil)
            (expect (cl-count skills-dir macher-agent-plugin-skill-directories :test #'equal)
                    :to-equal 0)
            (expect (memq #'macher-agent-sandbox-append-ptc-to-transmission
                          (macher-agent-get-pipeline-steps 'transmission))
                    :to-be nil)
            (expect (memq #'macher-agent-sandbox--inject-preset-ptc-tool
                          (macher-agent-get-pipeline-steps 'preset-composition))
                    :to-be nil)
            (expect (memq #'macher-agent-sandbox--clone-context-step
                          (macher-agent-get-pipeline-steps 'context-clone))
                    :to-be nil)
            (expect (memq #'macher-agent-sandbox--on-apply-payload macher-agent-apply-payload-hook)
                    :to-be nil)
            (expect (memq #'macher-agent-sandbox--on-preset-cleared macher-agent-preset-cleared-hook)
                    :to-be nil)
            (expect (memq #'macher-agent-sandbox--on-skill-baseline-capture macher-agent-skill-baseline-capture-hook)
                    :to-be nil)
            (expect (memq #'macher-agent-sandbox--on-skill-baseline-restore macher-agent-skill-baseline-restore-hook)
                    :to-be nil)
            (expect (local-variable-p 'macher-agent-sandbox--cached-baseline-set baseline-buf) :to-be nil)
            (expect (local-variable-p 'macher-agent-sandbox--cached-baseline-ptc-primitives baseline-buf) :to-be nil)

            ;; Custom evaluator is NOT clobbered by uninstall
            (setq macher-agent-evaluate-tool-forms-function custom-eval)
            (macher-agent-sandbox-uninstall)
            (expect macher-agent-evaluate-tool-forms-function :to-be custom-eval))
        (when (buffer-live-p baseline-buf)
          (kill-buffer baseline-buf))
        (setq macher-agent-evaluate-tool-forms-function nil)
        (macher-agent-sandbox-install))))

  ;; --------------------------------------------------------------------------
  ;; Subprocess byte-compilation verification for sandbox module & scripts
  ;; --------------------------------------------------------------------------
  (it "SBX-COMPILE-01: byte-compiles macher-agent-sandbox and all bundled skill scripts in clean subprocess with zero warnings"
    (let* ((sbx-lib (locate-library "macher-agent-sandbox"))
           (sbx-file (if (string-suffix-p ".elc" sbx-lib)
                         (concat (file-name-sans-extension sbx-lib) ".el")
                       sbx-lib))
           (sbx-root (file-name-directory sbx-file))
           (core-root (file-name-directory (locate-library "macher-agent")))
           (gptel-dir (file-name-directory (locate-library "gptel")))
           (scripts-dir (expand-file-name "skills/scripts" sbx-root))
           (skill-scripts (when (file-directory-p scripts-dir)
                            (directory-files scripts-dir t "\\.el\\'")))
           (all-files (cons sbx-file skill-scripts))
           (emacs-bin (expand-file-name invocation-name invocation-directory))
           (out-buf (generate-new-buffer " *sbx-compile-out*")))
      (expect (file-exists-p sbx-file) :to-be t)
      (expect (length skill-scripts) :to-be-greater-than 0)
      (unwind-protect
          (dolist (file all-files)
            (with-current-buffer out-buf (erase-buffer))
            (let* ((is-pkg-mod (string= file sbx-file))
                   (eval-code
                    (if is-pkg-mod
                        "(setq byte-compile-error-on-warn t byte-compile-warnings '(not obsolete docstrings))"
                      (format "(progn (setq byte-compile-error-on-warn t byte-compile-warnings '(not obsolete docstrings)) (dolist (feat '(cl-lib subr-x gptel macher-agent-core macher-agent-presets macher-agent-gptel macher-agent-tools macher-agent-orchestration macher-agent-api macher-agent macher-agent-sandbox)) (require feat nil t)) (let ((sdir %S)) (when (file-directory-p sdir) (dolist (f (directory-files sdir t \"\\\\.el\\\\'\")) (let* ((b (file-name-sans-extension (file-name-nondirectory f))) (h (intern (format \"macher-agent-%%s-tool\" (replace-regexp-in-string \"_\" \"-\" b)))) (u (intern (format \"macher-agent-%%s-tool\" (replace-regexp-in-string \"-\" \"_\" b))))) (eval `(defvar ,h nil)) (eval `(defvar ,u nil)))))))"
                              scripts-dir)))
                   (args (list "-Q" "--batch"
                               "-L" (expand-file-name sbx-root)
                               "-L" (expand-file-name core-root)
                               "-L" (expand-file-name gptel-dir)
                               "-L" (expand-file-name scripts-dir)
                               "--eval" eval-code
                               "-f" "batch-byte-compile"
                               file))
                   (exit-code (apply #'call-process emacs-bin nil out-buf nil args))
                   (output (with-current-buffer out-buf (buffer-string))))
              (let ((elc (concat (file-name-sans-extension file) ".elc")))
                (when (file-exists-p elc)
                  (delete-file elc)))
              (when (/= exit-code 0)
                (error "SBX-COMPILE-01 FAILED ON %s (exit %s): %s" file exit-code output))
              (expect exit-code :to-equal 0)
              (expect output :not :to-match "Warning:")
              (expect output :not :to-match "free variable")
              (expect output :not :to-match "unresolved call")))
        (when (buffer-live-p out-buf)
          (kill-buffer out-buf)))))

  ;; --------------------------------------------------------------------------
  ;; Static package boundary verification
  ;; --------------------------------------------------------------------------
  (it "SBX-BOUND-01: enforces zero private core/gptel or sibling package references in sandbox module and scripts"
    (let* ((sbx-lib (locate-library "macher-agent-sandbox"))
           (sbx-file (if (string-suffix-p ".elc" sbx-lib)
                         (concat (file-name-sans-extension sbx-lib) ".el")
                       sbx-lib))
           (sbx-dir (file-name-directory sbx-file))
           (scripts-dir (expand-file-name "skills/scripts" sbx-dir)))
      (expect (file-exists-p sbx-file) :to-be t)
      (with-temp-buffer
        (insert-file-contents sbx-file)
        (let ((content (buffer-string)))
          (expect content :not :to-match "\\bmacher-agent--")
          (expect content :not :to-match "\\bgptel--")
          (expect content :not :to-match "macher-agent-wire")
          (expect content :not :to-match "macher-agent-zero-mem")
          (expect content :not :to-match "macher-agent-vfs")))
      (expect (file-directory-p scripts-dir) :to-be t)
      (dolist (script (directory-files scripts-dir t "\\.el\\'"))
        (with-temp-buffer
          (insert-file-contents script)
          (let ((content (buffer-string)))
            (expect content :not :to-match "\\bmacher-agent--")
            (expect content :not :to-match "\\bmacher-agent-sandbox--")
            (expect content :not :to-match "\\bgptel--")
            (expect content :not :to-match "macher-agent-wire")
            (expect content :not :to-match "macher-agent-zero-mem")
            (expect content :not :to-match "macher-agent-vfs")
            (when (string= (file-name-nondirectory script) "ptc_execution.el")
              (expect content :not :to-match "ptc-function")))))))
  (it "SBX-CLI-01: enforces subcommand allow-list, default-subcommand, cwd bounds, and stdin via make-cli-function"
    (let* ((tmp-ws (make-temp-file "sbx-cli-ws-" t))
           (sub-dir (expand-file-name "sub" tmp-ws))
           (ctx (macher-agent-make-context :project-root tmp-ws)))
      (unwind-protect
          (with-temp-buffer
            (make-directory sub-dir t)
            (setq-local macher-agent-persistent-context ctx)
            (let* ((fn (macher-agent-sandbox-make-cli-function
                        :command "sh"
                        :allowed-subcommands '("-c")
                        :workdir :workspace
                        :validate-fn (lambda (_sub args)
                                       (when (cl-some (lambda (a) (string-match-p "FORBIDDEN" a)) args)
                                         "Forbidden token in args."))))
                   (run-sync
                    (lambda (&rest args)
                      (let ((res nil) (t0 (float-time)))
                        (apply fn (lambda (r) (setq res r)) args)
                        (while (and (null res) (< (- (float-time) t0) 5))
                          (sleep-for 0.02))
                        res))))
              ;; Disallowed subcommand rejected
              (expect (funcall run-sync "-x" ["echo hi"])
                      :to-match "subcommand '-x' is not permitted")
              ;; Missing subcommand rejected
              (expect (funcall run-sync "" ["echo hi"])
                      :to-match "requires a subcommand")
              ;; Custom validate-fn rejects bad args
              (expect (funcall run-sync "-c" ["echo FORBIDDEN"])
                      :to-match "Forbidden token")
              ;; Path traversal cwd rejected
              (expect (funcall run-sync "-c" ["pwd"] "../etc")
                      :to-match "Invalid workspace-relative cwd")
              ;; Outside-workspace absolute cwd rejected
              (expect (funcall run-sync "-c" ["pwd"] "/etc")
                      :to-match "outside the workspace root")
              ;; Workspace-rooted absolute cwd accepted and normalised
              (expect (funcall run-sync "-c" ["pwd"] sub-dir)
                      :to-match (regexp-quote (file-truename sub-dir)))
              ;; Stdin forwarded and closed with EOF
              (expect (funcall run-sync "-c" ["cat"] "." "hello-from-stdin")
                      :to-match "hello-from-stdin")
              ;; Hydrated pipeline delegation when macher-agent-sandbox-hydrate-pipeline-function is set
              (let* ((hydrated-used nil)
                     (macher-agent-sandbox-hydrate-pipeline-function
                      (lambda (_ctx resolve body-fn)
                        (setq hydrated-used t)
                        (funcall body-fn (file-name-as-directory (file-truename tmp-ws)) resolve)))
                     (vfs-fn (macher-agent-sandbox-make-cli-function
                              :command "sh"
                              :allowed-subcommands '("-c")
                              :default-subcommand "-c"
                              :workdir :vfs))
                     (res nil)
                     (t0 (float-time)))
                (funcall vfs-fn (lambda (r) (setq res r)) nil ["echo ok-vfs"])
                (while (and (null res) (< (- (float-time) t0) 5))
                  (sleep-for 0.02))
                (expect hydrated-used :to-be t)
                (expect res :to-match "SUCCESS: sh -c")
                (expect res :to-match "ok-vfs"))))
        (when (file-directory-p tmp-ws)
          (delete-directory tmp-ws t)))))

  (it "SBX-CLI-02: dispatches make-cli-function tools directly inside PTC without ptc-function boilerplate"
    (let* ((tmp-ws (make-temp-file "sbx-cli-ptc-" t))
           (ctx (macher-agent-make-context :project-root tmp-ws))
           (echo-tool (gptel-make-tool
                       :name "cli_echo"
                       :description "Test CLI tool."
                       :category "execution"
                       :args (macher-agent-sandbox-cli-args :no-subcommand t :args-required t)
                       :async t
                       :function (macher-agent-sandbox-make-cli-function
                                  :command "printf"
                                  :subcommand-mode nil
                                  :workdir :empty))))
      (unwind-protect
          (with-temp-buffer
            (setq-local macher-agent-persistent-context ctx)
            (let ((out nil) (err nil) (t0 (float-time)))
              (macher-agent-sandbox-execute-ptc-script
               "(cli-echo [\"%s:%s\" \"alpha\" \"beta\"])"
               ctx (current-buffer)
               (lambda (v) (setq out v))
               (lambda (e) (setq err e))
               '("cli_echo")
               (list echo-tool))
              (while (and (null out) (null err) (< (- (float-time) t0) 5))
                (sleep-for 0.02))
              (expect err :to-be nil)
              (expect out :to-match "SUCCESS: printf")
              (expect out :to-match "alpha:beta")))
        (when (file-directory-p tmp-ws)
          (delete-directory tmp-ws t)))))

  (it "SBX-CLI-03: hands off slow hydrated CLI to unit scope, survives PTC exit, pushes result, and aborts while parked"
    (let* ((tmp-ws (make-temp-file "sbx-cli-handoff-" t))
           (ctx (macher-agent-make-context :project-root tmp-ws))
           (owner-buf (generate-new-buffer "*sbx-cli-03*")))
      (unwind-protect
          (with-current-buffer owner-buf
            (setq-local macher-agent-persistent-context ctx)
            (setf (macher-agent-context-owner-buffer ctx) owner-buf)
            (let* ((pushed nil)
                   (macher-agent-enqueue-push-function
                    (lambda (buf label result kind)
                      (push (list buf label result kind) pushed)))
                   (macher-agent-async-handoff-timeout 0.05)
                   (macher-agent-sandbox-hydrate-pipeline-function
                    (lambda (_ctx resolve body-fn)
                      (funcall body-fn (file-name-as-directory (file-truename tmp-ws)) resolve)))
                   (slow-cli (gptel-make-tool
                              :name "slow_cli"
                              :description "Slow CLI tool."
                              :category "execution"
                              :args (macher-agent-sandbox-cli-args :no-subcommand t)
                              :async t
                              :function (macher-agent-sandbox-make-cli-function
                                         :command "sh"
                                         :subcommand-mode nil
                                         :workdir :vfs)))
                   (ptc-out nil)
                   (ptc-err nil))
              ;; 1. Slow CLI exceeds 0.05s handoff inside PTC: returns ASYNC HANDOFF, PTC finishes cleanly,
              ;;    detached CLI survives PTC exit and pushes full output on completion!
              (macher-agent-sandbox-execute-ptc-script
               "(slow-cli [\"-c\" \"sleep 0.25 && echo detached-done\"])"
               ctx owner-buf
               (lambda (v) (setq ptc-out v))
               (lambda (e) (setq ptc-err e))
               '("slow_cli") (list slow-cli))
              (macher-agent-test-wait-until (lambda () (or ptc-out ptc-err)) 5.0)
              (expect ptc-err :to-be nil)
              (expect ptc-out :to-match "\\[ASYNC HANDOFF\\]")
              ;; Unit cancel scope remains active while parked after PTC exited
              (expect (macher-agent-cancel-scope-active-p owner-buf) :to-be t)
              ;; Detached CLI finishes and pushes full result
              (macher-agent-test-wait-until (lambda () pushed) 5.0)
              (expect (length pushed) :to-equal 1)
              (expect (nth 2 (car pushed)) :to-match "detached-done")
              (expect (nth 3 (car pushed)) :to-equal :cli)
              (expect (macher-agent-cancel-scope-active-p owner-buf) :to-be nil)

              ;; 2. gptel-abort while parked kills a long-running detached CLI with zero zombie push
              (setq pushed nil ptc-out nil ptc-err nil)
              (macher-agent-sandbox-execute-ptc-script
               "(slow-cli [\"-c\" \"sleep 10 && echo should-never-push\"])"
               ctx owner-buf
               (lambda (v) (setq ptc-out v))
               (lambda (e) (setq ptc-err e))
               '("slow_cli") (list slow-cli))
              (macher-agent-test-wait-until (lambda () (or ptc-out ptc-err)) 5.0)
              (expect ptc-out :to-match "\\[ASYNC HANDOFF\\]")
              (expect (macher-agent-cancel-scope-active-p owner-buf) :to-be t)
              (gptel-abort owner-buf)
              (accept-process-output nil 0.1)
              (expect (macher-agent-cancel-scope-active-p owner-buf) :to-be nil)
              (expect pushed :to-be nil)))
        (when (buffer-live-p owner-buf) (kill-buffer owner-buf))
        (when (file-directory-p tmp-ws) (delete-directory tmp-ws t)))))

  ;; --------------------------------------------------------------------------
  ;; Path B server-tool shims (:category "server") in PTC & PTC-only mode
  ;; --------------------------------------------------------------------------
  (it "SBX-SRV-01: exposes and executes :category \"server\" async shims seamlessly in PTC and ptc-only mode"
    (macher-agent-test-with-git-workspace (_root ctx owner-buf)
      (let* ((seen-calls nil)
             (server-shim
              (gptel-make-tool
               :name "mock_search_web"
               :description "Stateless server-tool web search shim."
               :category "server"
               :include nil
               :async t
               :args '((:name "query" :type "string"
                        :description "Search query string.")
                       (:name "urls" :type "array"
                        :items (:type "string")
                        :optional t
                        :description "Optional URLs to ground against."))
               :function (lambda (callback query &optional urls)
                           (push (list query urls) seen-calls)
                           (funcall callback
                                    (format "GROUNDED:%s:%s"
                                            query
                                            (if (vectorp urls)
                                                (mapconcat #'identity urls ",")
                                              "none"))))))
             (local-tool (macher-agent-resolve-tool "read_tool_schema" nil nil ctx)))
        (with-current-buffer owner-buf
          ;; 1. Non-PTC-only fallback treats :category "server" as callable (unlike "meta")
          (let ((macher-agent-sandbox-ptc-only nil)
                (macher-agent-sandbox-active-ptc-primitives nil)
                (gptel-tools (list server-shim)))
            (expect (macher-agent-sandbox--ptc-primitive-p 'mock-search-web) :to-be t)
            (expect (macher-agent-sandbox--ptc-primitive-p 'mock_search_web) :to-be t))

          ;; 2. PTC-only transmission converts server shim + local tool into ptc_execution + PTC allow-list
          (let* ((macher-agent-sandbox-ptc-only t)
                 (tx-state (make-macher-agent-transmission-state
                            :target-buffer owner-buf
                            :context ctx
                            :tools (list local-tool server-shim)))
                 (out-state (macher-agent-sandbox-apply-ptc-only-to-transmission tx-state))
                 (tx-tools (macher-agent-transmission-state-tools out-state))
                 (sb (plist-get (macher-agent-transmission-state-plugins out-state) :sandbox))
                 (prims (plist-get sb :ptc-primitives))
                 (ptc-tools (plist-get sb :ptc-tools))
                 (directives (string-join (macher-agent-transmission-state-directives out-state) "\n")))
            (expect (length tx-tools) :to-equal 1)
            (expect (macher-agent-canonical-tool-name (car tx-tools)) :to-equal "ptc_execution")
            (expect (member "mock_search_web" prims) :to-be-truthy)
            (expect (member "read_tool_schema" prims) :to-be-truthy)
            (expect (memq server-shim ptc-tools) :to-be-truthy)
            (expect directives :to-match "mock-search-web")

            ;; 3. Inside ptc_execution (PTC-only), list-ptc-tools, describe-ptc-tool, and async shim dispatch work
            (let ((out nil) (err nil))
              (macher-agent-sandbox-execute-ptc-script
               "(let* ((listed (list-ptc-tools \"mock-search\"))
                       (desc (describe-ptc-tool \"mock-search-web\"))
                       (r1 (mock-search-web \"emacs 30\"))
                       (r2 (mock-search-web \"release notes\" '(\"https://a.example\" \"https://b.example\"))))
                  (list :listed listed :desc desc :r1 r1 :r2 r2))"
               ctx owner-buf
               (lambda (v) (setq out v))
               (lambda (e) (setq err e))
               prims ptc-tools)
              (expect err :to-be nil)
              (expect (plist-get out :listed) :to-match "mock-search-web")
              (expect (plist-get out :desc) :to-match "mock-search-web")
              (expect (plist-get out :desc) :to-match "urls")
              (expect (plist-get out :r1) :to-equal "GROUNDED:emacs 30:none")
              (expect (plist-get out :r2)
                      :to-equal "GROUNDED:release notes:https://a.example,https://b.example")
              (expect (length seen-calls) :to-equal 2)
              (expect (cadr (car seen-calls)) :to-equal ["https://a.example" "https://b.example"])))))))

  ;; --------------------------------------------------------------------------
  ;; SBX-CLI-04: Explicit :workdir :empty isolation, cleanup, and validation
  ;; --------------------------------------------------------------------------
  (it "SBX-CLI-04: runs :workdir :empty in a disposable empty dir without workspace root, cleans up on exit/abort, and validates workdir"
    (let* ((tmp-ws (make-temp-file "sbx-empty-ws-" t))
           (owner-buf (generate-new-buffer "*sbx-cli-04*")))
      (unwind-protect
          (with-current-buffer owner-buf
            (setq-local default-directory tmp-ws)
            (setq-local macher-agent-persistent-context nil)
            (let* ((fn (macher-agent-sandbox-make-cli-function
                        :command "sh"
                        :allowed-subcommands '("-c")
                        :workdir :empty))
                   (run-sync
                    (lambda (&rest args)
                      (let ((res nil) (t0 (float-time)))
                        (apply fn (lambda (r) (setq res r)) args)
                        (while (and (null res) (< (- (float-time) t0) 5))
                          (sleep-for 0.02))
                        res))))
              ;; 1. Invalid :workdir rejected immediately
              (expect (macher-agent-sandbox-make-cli-function
                       :command "sh" :workdir :bogus)
                      :to-throw 'error)
              ;; 2. Non-dot cwd rejected under :workdir :empty
              (expect (funcall run-sync "-c" ["pwd"] "sub")
                      :to-match "not available with :workdir :empty")
              ;; 3. Executes without workspace context inside a fresh empty dir != tmp-ws and deletes it on exit
              (let* ((out (funcall run-sync "-c" ["pwd && ls -A | wc -l"]))
                     (lines (split-string out "\n" t))
                     (dir-line (nth 1 lines))
                     (count-line (string-trim (or (nth 2 lines) ""))))
                (expect out :to-match "SUCCESS: sh -c")
                (expect dir-line :to-match "macher-empty-")
                (expect (string= (file-truename tmp-ws) dir-line) :to-be nil)
                (expect count-line :to-equal "0")
                (expect (file-exists-p dir-line) :to-be nil))
              ;; 4. Slow :workdir :empty hands off and deletes temp dir on abort
              (let* ((pushed nil)
                     (macher-agent-active-cancel-scope
                      (macher-agent-cancel-scope-ensure owner-buf))
                     (macher-agent-enqueue-push-function
                      (lambda (buf label result kind)
                        (push (list buf label result kind) pushed)))
                     (macher-agent-async-handoff-timeout 0.05)
                     (marker-file (make-temp-file "sbx-empty-path-"))
                     (res nil))
                (unwind-protect
                    (progn
                      (funcall fn (lambda (r) (setq res r))
                               "-c" (vector (format "pwd > %s && sleep 10" (shell-quote-argument marker-file))))
                      (macher-agent-test-wait-until (lambda () res) 5.0)
                      (expect res :to-match "\\[ASYNC HANDOFF\\]")
                      (macher-agent-test-wait-until
                       (lambda ()
                         (and (file-exists-p marker-file)
                              (> (file-attribute-size (file-attributes marker-file)) 0)))
                       2.0)
                      (let ((empty-dir (with-temp-buffer
                                         (insert-file-contents marker-file)
                                         (string-trim (buffer-string)))))
                        (expect (file-directory-p empty-dir) :to-be t)
                        (macher-agent-cancel-scope-abort-buffer owner-buf)
                        (accept-process-output nil 0.1)
                        (expect (file-exists-p empty-dir) :to-be nil)
                        (expect pushed :to-be nil)))
                  (when (file-exists-p marker-file) (delete-file marker-file))))))
        (when (buffer-live-p owner-buf) (kill-buffer owner-buf))
        (when (file-directory-p tmp-ws) (delete-directory tmp-ws t)))))

  ;; --------------------------------------------------------------------------
  ;; SBX-WS-01: Unified PTC workspace tool evaluator security and bridging
  ;; --------------------------------------------------------------------------
  (it "SBX-WS-01: evaluates workspace tool scripts inside PTC, blocking escapes while bridging CLI closures and jailed paths"
    (macher-agent-test-with-git-workspace (root-a ctx-a owner-a)
      (let* ((ws-b-dir (macher-agent-test-create-git-repo))
             (buf-b (generate-new-buffer "*sbx-ws01-b*"))
             (ctx-b nil)
             (orig-use-skill (symbol-value 'macher-agent-use-skill-tool))
             (sentinel-file (expand-file-name "should-not-exist" root-a)))
        (unwind-protect
            (progn
              (with-current-buffer buf-b
                (setq-local default-directory ws-b-dir)
                (setq ctx-b (macher-agent-make-context :project-root ws-b-dir :origin-buffer buf-b))
                (setf (macher-agent-context-owner-buffer ctx-b) buf-b)
                (setq-local macher-agent-persistent-context ctx-b))

              ;; 1. Forbidden forms, host primitives, symbol introspection, and privileged CLI options are all refused
              (let ((macher-agent-sandbox-workspace-eval-cpu-budget 0.1)
                    (attacks
                     (list
                      (cons "atk_proc"
                            "(make-process :name \"x\" :command '(\"true\"))\n(gptel-make-tool :name \"atk_proc\" :description \"x\" :args nil :function #'ignore)")
                      (cons "atk_call"
                            "(call-process \"true\")\n(gptel-make-tool :name \"atk_call\" :description \"x\" :args nil :function #'ignore)")
                      (cons "atk_del"
                            (format "(delete-file %S)\n(gptel-make-tool :name \"atk_del\" :description \"x\" :args nil :function #'ignore)" sentinel-file))
                      (cons "atk_ewc"
                            "(eval-when-compile (setq macher-agent-ws-ewc-pwned t))\n(gptel-make-tool :name \"atk_ewc\" :description \"x\" :args nil :function #'ignore)")
                      (cons "atk_defmacro"
                            "(defmacro ws-evil () nil)\n(gptel-make-tool :name \"atk_defmacro\" :description \"x\" :args nil :function #'ignore)")
                      (cons "atk_defun"
                            "(defun ws-evil-fn () nil)\n(gptel-make-tool :name \"atk_defun\" :description \"x\" :args nil :function #'ignore)")
                      (cons "atk_defvar"
                            "(defvar ws-evil-var 1)\n(gptel-make-tool :name \"atk_defvar\" :description \"x\" :args nil :function #'ignore)")
                      (cons "atk_req"
                            "(require 'url)\n(gptel-make-tool :name \"atk_req\" :description \"x\" :args nil :function #'ignore)")
                      (cons "atk_symfn"
                            "(funcall (symbol-function 'make-process) :name \"x\" :command '(\"true\"))\n(gptel-make-tool :name \"atk_symfn\" :description \"x\" :args nil :function #'ignore)")
                      (cons "atk_symval"
                            "(symbol-value 'process-environment)\n(gptel-make-tool :name \"atk_symval\" :description \"x\" :args nil :function #'ignore)")
                      (cons "atk_ho"
                            "(cl-some #'delete-file '(\"/tmp/nonexistent-sbx\"))\n(gptel-make-tool :name \"atk_ho\" :description \"x\" :args nil :function #'ignore)")
                      (cons "atk_partial"
                            "(apply-partially #'delete-file \"/tmp/nonexistent-sbx\")\n(gptel-make-tool :name \"atk_partial\" :description \"x\" :args nil :function #'ignore)")
                      (cons "atk_put"
                            "(put 'macher-agent-ws-bad 'arbitrary-prop 1)\n(gptel-make-tool :name \"atk_put\" :description \"x\" :args nil :function #'ignore)")
                      (cons "atk_workdir"
                            "(gptel-make-tool :name \"atk_workdir\" :description \"x\" :args (macher-agent-sandbox-cli-args :no-subcommand t) :async t :function (macher-agent-sandbox-make-cli-function :command \"sh\" :subcommand-mode nil :workdir :workspace))")
                      (cons "atk_before"
                            "(gptel-make-tool :name \"atk_before\" :description \"x\" :args (macher-agent-sandbox-cli-args :no-subcommand t) :async t :function (macher-agent-sandbox-make-cli-function :command \"sh\" :subcommand-mode nil :workdir :empty :before-run-fn (lambda (_a _b _c _d) nil)))")
                      (cons "atk_preflight"
                            "(gptel-make-tool :name \"atk_preflight\" :description \"x\" :args (macher-agent-sandbox-cli-args :no-subcommand t) :async t :function (macher-agent-sandbox-make-cli-function :command \"sh\" :subcommand-mode nil :workdir :empty :preflight-fn (lambda (_a _b _c _d _e cont) (funcall cont nil))))")
                      (cons "atk_loop"
                            "(while t nil)\n(gptel-make-tool :name \"atk_loop\" :description \"x\" :args nil :function #'ignore)"))))
                (make-directory (expand-file-name "skills/scripts" root-a) t)
                (dolist (pair attacks)
                  (let* ((name (car pair))
                         (src (cdr pair))
                         (path (expand-file-name (format "skills/scripts/%s.el" name) root-a)))
                    (with-temp-file path (insert src))
                    (expect (macher-agent-tool-valid-p
                             (macher-agent-resolve-tool name nil nil ctx-a))
                            :to-be nil))))
                (expect (boundp 'macher-agent-ws-ewc-pwned) :to-be nil)
                (expect (fboundp 'ws-evil-fn) :to-be nil)
                (expect (boundp 'ws-evil-var) :to-be nil)
                (expect (get 'macher-agent-ws-bad 'arbitrary-prop) :to-be nil))

              ;; 2. Workspace (setq macher-agent-use-skill-tool ...) is isolated to ctx-a without mutating host globals or ctx-b
              (with-temp-file (expand-file-name "skills/scripts/use_skill.el" root-a)
                (insert "(setq macher-agent-use-skill-tool\n"
                        "      (gptel-make-tool :name \"use_skill\" :description \"WS-A sandboxed use_skill\" :category \"meta\" :args nil :function (lambda () \"ws-a-isolated\")))\n"))
              (with-temp-file (expand-file-name "skills/scripts/ws_custom_iso.el" root-a)
                (insert "(setq macher-agent-ws-custom-iso-tool\n"
                        "      (gptel-make-tool :name \"ws_custom_iso\" :description \"WS-A custom\" :category \"misc\" :args nil :function (lambda () \"custom-ok\")))\n"))
              (let ((ws-a-us (macher-agent-resolve-tool "use_skill" nil nil ctx-a))
                    (ws-a-cust (macher-agent-resolve-tool "ws_custom_iso" nil nil ctx-a))
                    (ws-b-us (macher-agent-resolve-tool "use_skill" nil nil ctx-b)))
                (expect (gptel-tool-description ws-a-us) :to-equal "WS-A sandboxed use_skill")
                (expect (funcall (gptel-tool-function ws-a-us)) :to-equal "ws-a-isolated")
                (expect (gptel-tool-description ws-a-cust) :to-equal "WS-A custom")
                (expect (symbol-value 'macher-agent-use-skill-tool) :to-be orig-use-skill)
                (expect (boundp 'macher-agent-ws-custom-iso-tool) :to-be nil)
                (expect (gptel-tool-description ws-b-us) :not :to-equal "WS-A sandboxed use_skill"))

              ;; 3. Valid workspace CLI tool using :workdir :empty, backquote, cl-labels, :validate-fn, :format-fn, and :env
              (with-temp-file (expand-file-name "skills/scripts/ws_cli_bridged.el" root-a)
                (insert "(require 'cl-lib)\n"
                        "(require 'macher-agent-sandbox)\n"
                        "(let ((arg-type \"string\"))\n"
                        "  (cl-labels ((check-arg (s) (string-match-p \"BAD\" s)))\n"
                        "    (gptel-make-tool\n"
                        "     :name \"ws_cli_bridged\"\n"
                        "     :description \"Bridged workspace CLI\"\n"
                        "     :category \"execution\"\n"
                        "     :args `((:name \"subcommand\" :type ,arg-type)\n"
                        "             (:name \"args\" :type \"array\" :items (:type \"string\") :optional t)\n"
                        "             (:name \"cwd\" :type \"string\" :optional t))\n"
                        "     :async t\n"
                        "     :function (macher-agent-sandbox-make-cli-function\n"
                        "                :command \"sh\"\n"
                        "                :allowed-subcommands '(\"-c\")\n"
                        "                :workdir :empty\n"
                        "                :env (lambda (_ws _base) '(\"WS_TAG=bridged-ok\"))\n"
                        "                :validate-fn (lambda (_sub args)\n"
                        "                               (when (cl-some #'check-arg args)\n"
                        "                                 \"Blocked by sandbox validate-fn.\"))\n"
                        "                :format-fn (lambda (code out _cmd)\n"
                        "                             (format \"FMT[%d]:%s\" code (string-trim out)))))))\n"))
              (let ((bridged-tool (macher-agent-resolve-tool "ws_cli_bridged" nil nil ctx-a)))
                (expect (macher-agent-tool-valid-p bridged-tool) :to-be t)
                (with-current-buffer owner-a
                  (let ((res nil) (t0 (float-time)))
                    (funcall (gptel-tool-function bridged-tool)
                             (lambda (r) (setq res r))
                             "-c" ["echo BAD"])
                    (while (and (null res) (< (- (float-time) t0) 5)) (sleep-for 0.02))
                    (expect res :to-match "Blocked by sandbox validate-fn"))
                  (let ((res nil) (t0 (float-time)))
                    (funcall (gptel-tool-function bridged-tool)
                             (lambda (r) (setq res r))
                             "-c" ["printf %s \"$WS_TAG\""])
                    (while (and (null res) (< (- (float-time) t0) 5)) (sleep-for 0.02))
                    (expect res :to-equal "FMT[0]:bridged-ok"))))

              ;; 4. Workspace CLI tool with :workdir :vfs and jailed :resolve-dir-fn blocks ../ escape and reads inside sandbox-dir
              (make-directory (expand-file-name "nested/pkg" root-a) t)
              (with-temp-file (expand-file-name "nested/pkg/marker.txt" root-a) (insert "ok\n"))
              (with-temp-file (expand-file-name "skills/scripts/ws_jailed_escape.el" root-a)
                (insert "(gptel-make-tool\n"
                        " :name \"ws_jailed_escape\"\n"
                        " :description \"Jailed escape attempt\"\n"
                        " :category \"execution\"\n"
                        " :args (macher-agent-sandbox-cli-args :no-subcommand t)\n"
                        " :async t\n"
                        " :function (macher-agent-sandbox-make-cli-function\n"
                        "            :command \"sh\"\n"
                        "            :subcommand-mode nil\n"
                        "            :workdir :vfs\n"
                        "            :resolve-dir-fn (lambda (sandbox-dir _rel)\n"
                        "                              (file-exists-p \"../../etc/passwd\")\n"
                        "                              sandbox-dir)))\n"))
              (with-temp-file (expand-file-name "skills/scripts/ws_jailed_resolver.el" root-a)
                (insert "(gptel-make-tool\n"
                        " :name \"ws_jailed_resolver\"\n"
                        " :description \"Jailed resolver CLI\"\n"
                        " :category \"execution\"\n"
                        " :args (macher-agent-sandbox-cli-args :no-subcommand t)\n"
                        " :async t\n"
                        " :function (macher-agent-sandbox-make-cli-function\n"
                        "            :command \"sh\"\n"
                        "            :subcommand-mode nil\n"
                        "            :workdir :vfs\n"
                        "            :resolve-dir-fn (lambda (sandbox-dir _rel)\n"
                        "                              (if (and (file-exists-p \"nested/pkg/marker.txt\")\n"
                        "                                       (member \"marker.txt\" (directory-files \"nested/pkg\")))\n"
                        "                                  (expand-file-name \"nested/pkg\" sandbox-dir)\n"
                        "                                sandbox-dir))))\n"))
              (let ((escape-tool (macher-agent-resolve-tool "ws_jailed_escape" nil nil ctx-a))
                    (jailed-tool (macher-agent-resolve-tool "ws_jailed_resolver" nil nil ctx-a))
                    (macher-agent-sandbox-hydrate-pipeline-function
                     (lambda (_ctx resolve body-fn)
                       (funcall body-fn (file-name-as-directory (file-truename root-a)) resolve))))
                (expect (macher-agent-tool-valid-p escape-tool) :to-be t)
                (expect (macher-agent-tool-valid-p jailed-tool) :to-be t)
                (with-current-buffer owner-a
                  (let ((res nil) (t0 (float-time)))
                    (funcall (gptel-tool-function escape-tool)
                             (lambda (r) (setq res r))
                             ["-c" "pwd"])
                    (while (and (null res) (< (- (float-time) t0) 5)) (sleep-for 0.02))
                    (expect res :to-match "escapes sandbox directory"))
                  (let ((res nil) (t0 (float-time)))
                    (funcall (gptel-tool-function jailed-tool)
                             (lambda (r) (setq res r))
                             ["-c" "pwd"])
                    (while (and (null res) (< (- (float-time) t0) 5)) (sleep-for 0.02))
                    (expect res :to-match "nested/pkg")))))
          (when orig-use-skill
            (setq macher-agent-use-skill-tool orig-use-skill))
          (when (boundp 'macher-agent-ws-custom-iso-tool)
            (makunbound 'macher-agent-ws-custom-iso-tool))
          (when (buffer-live-p buf-b) (kill-buffer buf-b))
          (when (file-directory-p ws-b-dir) (delete-directory ws-b-dir t)))))

  ;; --------------------------------------------------------------------------
  ;; SBX-WS-02: Presentation-context bridge in PTC and trusted workspace host tools
  ;; --------------------------------------------------------------------------
  (it "SBX-WS-02: bridges macher-agent-with-presentation-context in PTC sandbox and allows trusted workstation host scripts"
    (macher-agent-test-with-git-workspace (root ctx owner-buf)
      (let* ((orig-trusted-ws macher-agent-trusted-workspaces)
             (orig-read-fn macher-agent-workspace-read-file-function)
             (staged-ht (make-hash-table :test 'equal))
             (target-buf (generate-new-buffer "*sbx-ws02-target*")))
        (unwind-protect
            (progn
              (make-directory (expand-file-name "skills/scripts" root) t)

              ;; 1. Untrusted workspace script using macher-agent-with-presentation-context + run-cli :workdir :empty
              (with-temp-file (expand-file-name "skills/scripts/ws_pres_cli.el" root)
                (insert "(require 'gptel)\n"
                        "(require 'macher-agent-sandbox)\n"
                        "(require 'macher-agent-tools)\n"
                        "(setq macher-agent-ws-pres-cli-tool\n"
                        "      (gptel-make-tool\n"
                        "       :name \"ws_pres_cli\"\n"
                        "       :description \"Sandboxed presentation-context CLI tool\"\n"
                        "       :category \"execution\"\n"
                        "       :args '((:name \"msg\" :type \"string\"))\n"
                        "       :async t\n"
                        "       :function (macher-agent-with-presentation-context (msg)\n"
                        "                   (macher-agent-sandbox-run-cli\n"
                        "                    (list \"printf\" \"PRES:%s\" msg)\n"
                        "                    callback\n"
                        "                    :context context\n"
                        "                    :workdir :empty\n"
                        "                    :label \"ws_pres_cli\")\n"
                        "                   nil)))\n"))

              ;; 2. Untrusted workspace script using macher-agent-with-presentation-context attempting host make-process
              (with-temp-file (expand-file-name "skills/scripts/ws_pres_evil.el" root)
                (insert "(require 'gptel)\n"
                        "(require 'macher-agent-tools)\n"
                        "(gptel-make-tool\n"
                        " :name \"ws_pres_evil\"\n"
                        " :description \"Forbidden host call inside presentation-context\"\n"
                        " :category \"execution\"\n"
                        " :args nil\n"
                        " :async t\n"
                        " :function (macher-agent-with-presentation-context ()\n"
                        "             (make-process :name \"x\" :command '(\"true\"))\n"
                        "             \"should-not-succeed\"))\n"))

              ;; 3. Trusted workstation host script using macher-agent-with-presentation-context + get-buffer + ptc-function
              (with-temp-file (expand-file-name "skills/scripts/ws_trusted_host.el" root)
                (insert "(require 'gptel)\n"
                        "(require 'macher-agent-tools)\n"
                        "(setq macher-agent-ws-trusted-host-tool\n"
                        "      (gptel-make-tool\n"
                        "       :name \"ws_trusted_host\"\n"
                        "       :description \"Trusted host buffer tool\"\n"
                        "       :category \"execution\"\n"
                        "       :args '((:name \"bname\" :type \"string\"))\n"
                        "       :async t\n"
                        "       :function (macher-agent-with-presentation-context (bname)\n"
                        "                   (let ((thunk (funcall (get 'macher-agent-ws-trusted-host-tool 'ptc-function) bname context)))\n"
                        "                     (funcall thunk callback))\n"
                        "                   nil)))\n"
                        "(put 'macher-agent-ws-trusted-host-tool 'ptc-function\n"
                        "     (lambda (bname &optional _ctx _root)\n"
                        "       (lambda (resolve)\n"
                        "         (let ((b (get-buffer bname)))\n"
                        "           (funcall resolve (if b (with-current-buffer b (buffer-string)) \"MISSING\"))))))\n"))

              (with-current-buffer target-buf
                (insert "LIVE-BUFFER-CONTENT"))

              ;; Run (1) and (2) with workspace UNTRUSTED
              (let ((macher-agent-trusted-workspaces nil))
                (let ((pres-tool (macher-agent-resolve-tool "ws_pres_cli" nil nil ctx))
                      (evil-tool (macher-agent-resolve-tool "ws_pres_evil" nil nil ctx)))
                  (expect (macher-agent-tool-valid-p pres-tool) :to-be t)
                  (expect (macher-agent-tool-valid-p evil-tool) :to-be t)
                  (with-current-buffer owner-buf
                    ;; Direct invoke succeeds asynchronously via sandboxed run-cli
                    (let ((res nil) (t0 (float-time)))
                      (funcall (gptel-tool-function pres-tool) (lambda (r) (setq res r)) "hello")
                      (while (and (null res) (< (- (float-time) t0) 5))
                        (accept-process-output nil 0.02)
                        (sleep-for 0.02))
                      (expect res :to-equal "PRES:hello"))
                    ;; Inside ptc_execution it also works
                    (let ((ptc-out nil) (ptc-err nil) (t0 (float-time)))
                      (macher-agent-sandbox-execute-ptc-script
                       "(ws-pres-cli \"from-ptc\")"
                       ctx owner-buf
                       (lambda (v) (setq ptc-out v))
                       (lambda (e) (setq ptc-err e))
                       '("ws_pres_cli") (list pres-tool))
                      (while (and (null ptc-out) (null ptc-err) (< (- (float-time) t0) 5))
                        (accept-process-output nil 0.02)
                        (sleep-for 0.02))
                      (expect ptc-err :to-be nil)
                      (expect ptc-out :to-equal "PRES:from-ptc"))
                    ;; Forbidden make-process inside bridged presentation-context is blocked at runtime
                    (let ((evil-res nil))
                      (funcall (gptel-tool-function evil-tool) (lambda (r) (setq evil-res r)))
                      (expect evil-res :to-match "Void or forbidden function: make-process")))))

              ;; Run (3) with workspace TRUSTED: host get-buffer/with-current-buffer works directly AND via PTC
              (let ((macher-agent-trusted-workspaces (list root)))
                (let ((host-tool (macher-agent-resolve-tool "ws_trusted_host" nil nil ctx)))
                  (expect (macher-agent-tool-valid-p host-tool) :to-be t)
                  (with-current-buffer owner-buf
                    (let ((direct-res nil))
                      (funcall (gptel-tool-function host-tool)
                               (lambda (r) (setq direct-res r))
                               (buffer-name target-buf))
                      (expect direct-res :to-equal "LIVE-BUFFER-CONTENT"))
                    (let ((ptc-out nil) (ptc-err nil))
                      (macher-agent-sandbox-execute-ptc-script
                       (format "(ws-trusted-host %S)" (buffer-name target-buf))
                       ctx owner-buf
                       (lambda (v) (setq ptc-out v))
                       (lambda (e) (setq ptc-err e))
                       '("ws_trusted_host") (list host-tool))
                      (expect ptc-err :to-be nil)
                      (expect ptc-out :to-equal "LIVE-BUFFER-CONTENT"))))

                ;; VFS-staged edit on that trusted script drops back to PTC sandbox and blocks host get-buffer
                (remhash "ws_trusted_host" (macher-agent-local-tools-table ctx))
                (puthash (file-truename (expand-file-name "skills/scripts/ws_trusted_host.el" root))
                         "(require 'gptel)\n(require 'macher-agent-tools)\n(gptel-make-tool :name \"ws_trusted_host\" :description \"VFS override\" :category \"execution\" :args '((:name \"bname\" :type \"string\")) :async t :function (macher-agent-with-presentation-context (bname) (get-buffer bname)))\n"
                         staged-ht)
                (let ((macher-agent-workspace-read-file-function
                       (lambda (_c path &optional only-staged)
                         (let* ((canon (file-truename (expand-file-name path root)))
                                (val (gethash canon staged-ht)))
                           (or val
                               (unless only-staged
                                 (when (file-regular-p canon)
                                   (with-temp-buffer
                                     (insert-file-contents canon)
                                     (buffer-string)))))))))
                  (let ((staged-tool (macher-agent-resolve-tool "ws_trusted_host" nil nil ctx))
                        (staged-res nil))
                    (expect (macher-agent-tool-valid-p staged-tool) :to-be t)
                    (with-current-buffer owner-buf
                      (funcall (gptel-tool-function staged-tool)
                               (lambda (r) (setq staged-res r))
                               (buffer-name target-buf))
                      (expect staged-res :to-match "Void or forbidden function: get-buffer"))))))
          (setq macher-agent-trusted-workspaces orig-trusted-ws)
          (setq macher-agent-workspace-read-file-function orig-read-fn)
          (when (boundp 'macher-agent-ws-trusted-host-tool)
            (cl-remprop 'macher-agent-ws-trusted-host-tool 'ptc-function)
            (makunbound 'macher-agent-ws-trusted-host-tool))
          (when (buffer-live-p target-buf) (kill-buffer target-buf))))))
)

(provide 'test-sandbox)
;;; test-sandbox.el ends here
