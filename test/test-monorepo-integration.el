;;; test-monorepo-integration.el --- 5-package monorepo integration tests -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; End-to-end integration test suite verifying all 5 monorepo packages
;; loaded together in a single hermetic Emacs session:
;;   1. `macher-agent'
;;   2. `macher-agent-wire'
;;   3. `macher-agent-zero-mem'
;;   4. `macher-agent-sandbox'
;;   5. `macher-agent-vfs'

;;; Code:

(unless (featurep 'macher-agent-monorepo-test-bootstrap)
  (setq load-prefer-newer t)
  (let* ((this-file (or load-file-name buffer-file-name))
         (this-dir (if this-file
                       (file-name-directory (expand-file-name this-file))
                     (expand-file-name default-directory)))
         (repo-root (or (locate-dominating-file this-dir "packages")
                        (locate-dominating-file default-directory "packages")
                        (expand-file-name ".." this-dir)))
         (push-front
          (lambda (dir)
            (when (and dir (file-directory-p dir))
              (let ((norm (file-name-as-directory (expand-file-name dir))))
                (setq load-path
                      (cons norm
                            (delete norm
                                    (delete (directory-file-name norm) load-path)))))))))
    (dolist (rel '("gptel"
                   "macher"
                   "packages/macher-agent"
                   "packages/macher-agent/test"
                   "packages/macher-agent/skills/scripts"
                   "packages/macher-agent-wire"
                   "packages/macher-agent-zero-mem"
                   "packages/macher-agent-sandbox"
                   "packages/macher-agent-vfs"
                   "packages/macher-agent-skills"
                   "test"))
      (funcall push-front (expand-file-name rel repo-root))))
  (provide 'macher-agent-monorepo-test-bootstrap))

(require 'cl-lib)
(require 'buttercup)
(require 'gptel)

;; Capture baseline prompt transforms BEFORE requiring any macher-agent package.
(defvar macher-agent-monorepo-test--pre-require-transforms
  (copy-sequence (default-value 'gptel-prompt-transform-functions))
  "Baseline `gptel-prompt-transform-functions' prior to requiring packages.")

(require 'macher-agent)
(require 'macher-agent-wire)
(require 'macher-agent-zero-mem)
(require 'macher-agent-sandbox)
(require 'macher-agent-vfs)
(require 'macher-agent-skills)

;; Capture prompt transforms AFTER requiring all 5 packages, BEFORE install.
(defvar macher-agent-monorepo-test--post-require-transforms
  (copy-sequence (default-value 'gptel-prompt-transform-functions))
  "Captured `gptel-prompt-transform-functions' immediately after `require'.")

(require 'macher-agent-test-helpers)

(defun macher-agent-monorepo-test--norm-dir (dir)
  "Return canonical directory string for DIR."
  (file-name-as-directory (expand-file-name dir)))

(describe "Monorepo 5-package end-to-end integration"

  ;; --------------------------------------------------------------------------
  ;; MONO-01: Pure require has zero load-time side effects
  ;; --------------------------------------------------------------------------
  (it "MONO-01: requiring all 5 packages does not mutate gptel-prompt-transform-functions before macher-agent-install"
    (expect (featurep 'macher-agent) :to-be-truthy)
    (expect (featurep 'macher-agent-wire) :to-be-truthy)
    (expect (featurep 'macher-agent-zero-mem) :to-be-truthy)
    (expect (featurep 'macher-agent-sandbox) :to-be-truthy)
    (expect (featurep 'macher-agent-vfs) :to-be-truthy)
    (expect (featurep 'macher-agent-skills) :to-be-truthy)

    ;; Current session check: requiring all 5 packages left transforms untouched
    (expect macher-agent-monorepo-test--post-require-transforms
            :to-equal macher-agent-monorepo-test--pre-require-transforms)
    (expect (memq #'macher-agent-fsm-hijack-transform
                  macher-agent-monorepo-test--post-require-transforms)
            :to-be nil)
    (expect (memq #'macher-agent-wire-finalize-transform
                  macher-agent-monorepo-test--post-require-transforms)
            :to-be nil)

    ;; All 4 plugins registered themselves on install/uninstall hooks
    (expect (memq #'macher-agent-wire-install macher-agent-install-hook) :to-be-truthy)
    (expect (memq #'macher-agent-zero-mem-install macher-agent-install-hook) :to-be-truthy)
    (expect (memq #'macher-agent-sandbox-install macher-agent-install-hook) :to-be-truthy)
    (expect (memq #'macher-agent-vfs-install macher-agent-install-hook) :to-be-truthy)
    (expect (memq #'macher-agent-skills-install macher-agent-install-hook) :to-be-truthy)
    (expect (memq #'macher-agent-wire-uninstall macher-agent-uninstall-hook) :to-be-truthy)
    (expect (memq #'macher-agent-zero-mem-uninstall macher-agent-uninstall-hook) :to-be-truthy)
    (expect (memq #'macher-agent-sandbox-uninstall macher-agent-uninstall-hook) :to-be-truthy)
    (expect (memq #'macher-agent-vfs-uninstall macher-agent-uninstall-hook) :to-be-truthy)
    (expect (memq #'macher-agent-skills-uninstall macher-agent-uninstall-hook) :to-be-truthy)

    ;; Hermetic subprocess check confirming clean require without any prior state
    (let* ((emacs-bin (expand-file-name invocation-name invocation-directory))
           (gptel-dir (file-name-directory (locate-library "gptel")))
           (macher-dir (file-name-directory (locate-library "macher")))
           (core-dir (file-name-directory (locate-library "macher-agent")))
           (wire-dir (file-name-directory (locate-library "macher-agent-wire")))
           (zm-dir (file-name-directory (locate-library "macher-agent-zero-mem")))
           (sbx-dir (file-name-directory (locate-library "macher-agent-sandbox")))
           (vfs-dir (file-name-directory (locate-library "macher-agent-vfs")))
           (eval-code
            (concat
             "(progn "
             "  (require 'gptel) "
             "  (let ((before (copy-sequence (default-value 'gptel-prompt-transform-functions)))) "
             "    (require 'macher-agent) "
             "    (require 'macher-agent-wire) "
             "    (require 'macher-agent-zero-mem) "
             "    (require 'macher-agent-sandbox) "
             "    (require 'macher-agent-vfs) "
             "    (let ((after (copy-sequence (default-value 'gptel-prompt-transform-functions)))) "
             "      (prin1 (list :unchanged (equal before after) "
             "                   :no-hijack (null (memq #'macher-agent-fsm-hijack-transform after)) "
             "                   :no-wire (null (memq #'macher-agent-wire-finalize-transform after)) "
             "                   :no-skill-dirs (null macher-agent-plugin-skill-directories))))))"))
           (out-buf (generate-new-buffer " *mono-01-subproc*")))
      (unwind-protect
          (let ((exit-code
                 (call-process emacs-bin nil (list out-buf nil) nil
                               "-Q" "--batch"
                               "-L" gptel-dir
                               "-L" macher-dir
                               "-L" core-dir
                               "-L" wire-dir
                               "-L" zm-dir
                               "-L" sbx-dir
                               "-L" vfs-dir
                               "--eval" "(setq load-prefer-newer t)"
                               "--eval" eval-code)))
            (expect exit-code :to-equal 0)
            (let ((res (with-current-buffer out-buf
                         (goto-char (point-min))
                         (read (current-buffer)))))
              (expect (listp res) :to-be t)
              (expect (plist-get res :unchanged) :to-be t)
              (expect (plist-get res :no-hijack) :to-be t)
              (expect (plist-get res :no-wire) :to-be t)
              (expect (plist-get res :no-skill-dirs) :to-be t)))
        (when (buffer-live-p out-buf)
          (kill-buffer out-buf)))))

  ;; --------------------------------------------------------------------------
  ;; MONO-02: macher-agent-install activates all 4 plugins, protocol & tools
  ;; --------------------------------------------------------------------------
  (it "MONO-02: macher-agent-install activates all 4 plugins, binds host protocols, registers skill dirs, and resolves tools across all packages"
    (macher-agent-test-reset-env)
    (macher-agent-install)

    ;; Core + Wire prompt transforms installed
    (expect (memq #'macher-agent-fsm-hijack-transform
                  (default-value 'gptel-prompt-transform-functions))
            :to-be-truthy)
    (expect (memq #'macher-agent-wire-finalize-transform
                  (default-value 'gptel-prompt-transform-functions))
            :to-be-truthy)

    ;; All plugin skill directories registered
    (let ((zm-skills (macher-agent-monorepo-test--norm-dir (macher-agent-zero-mem-skills-directory)))
          (sbx-skills (macher-agent-monorepo-test--norm-dir (macher-agent-sandbox-skills-directory)))
          (vfs-skills (macher-agent-monorepo-test--norm-dir (macher-agent-vfs-skills-directory)))
          (pack-skills (macher-agent-monorepo-test--norm-dir macher-agent-skills-directory)))
      (expect (member zm-skills macher-agent-plugin-skill-directories) :to-be-truthy)
      (expect (member sbx-skills macher-agent-plugin-skill-directories) :to-be-truthy)
      (expect (member vfs-skills macher-agent-plugin-skill-directories) :to-be-truthy)
      (expect (member pack-skills macher-agent-plugin-skill-directories) :to-be-truthy))

    ;; Host protocol bindings activated across all plugins
    (expect macher-agent-history-chars-function :to-be #'macher-agent-wire-history-chars)
    (expect macher-agent-conversation-source-buffer-function :to-be #'macher-agent-wire-source-buffer)
    (expect macher-agent-horizon-bounds-function :to-be #'macher-agent-wire-horizon-bounds)
    (expect macher-agent-evaluate-tool-forms-function :to-be #'macher-agent-sandbox-evaluate-tool-forms)
    (expect macher-agent-search-backend-function :to-be #'macher-agent-zero-mem-search)
    (expect macher-agent-workspace-read-file-function :to-be #'macher-agent-vfs-workspace-read-file)
    (expect macher-agent-workspace-list-files-function :to-be #'macher-agent-vfs-workspace-list-files)

    ;; Tools from all packages resolve cleanly through macher-agent-resolve-tool
    (macher-agent-test-with-git-workspace (_root ctx _owner-buf)
      (dolist (tool-name '("log_harness_issue"
                           "search_conversation_history"
                           "ptc_execution"
                           "delegate_tasks_to_subagents"
                           "read_media_in_workspace"
                           "read_buffer_in_workspace"
                           "wait_for_vfs_semaphore"
                           "inspect_context"
                           "edit_context"))
        (let ((resolved (macher-agent-resolve-tool tool-name nil nil ctx)))
          (expect (macher-agent-tool-valid-p resolved) :to-be t)
          (expect (gptel-tool-name resolved) :to-equal tool-name)))
      (expect (assq 'compact (macher-agent-workspace-skills-alist ctx)) :to-be-truthy)))

  ;; --------------------------------------------------------------------------
  ;; MONO-03: macher-agent-wire + macher-agent-zero-mem cooperation
  ;; --------------------------------------------------------------------------
  (it "MONO-03: wire and zero-mem cooperate end-to-end via host protocol and pre-truncate hook"
    (macher-agent-test-reset-env)
    (macher-agent-install)
    (let ((orig-buf (generate-new-buffer "*mono-03-chat*"))
          (tx-buf (generate-new-buffer "*mono-03-tx*")))
      (unwind-protect
          (let ((wbuf (macher-agent-wire-buffer-for orig-buf t))
                m-ob1 m-oe1 h1 m-ob2 m-oe2 h2)
            ;; Populate visible chat turns in orig-buf with live markers
            (with-current-buffer orig-buf
              (erase-buffer)
              (let ((b1 (point)))
                (insert "Turn 1: Quantum Lattice Protocol specification requires invariant alpha-9.\n\n")
                (let ((e1 (point)))
                  (setq m-ob1 (copy-marker b1)
                        m-oe1 (copy-marker e1)
                        h1 (macher-agent-wire-norm-hash orig-buf b1 e1))))
              (let ((b2 (point)))
                (insert "Turn 2: Latest active prompt discussing UI layout.\n\n")
                (let ((e2 (point)))
                  (setq m-ob2 (copy-marker b2)
                        m-oe2 (copy-marker e2)
                        h2 (macher-agent-wire-norm-hash orig-buf b2 e2)))))

            ;; Populate shadow wire buffer with two committed turns anchored to orig-buf
            (with-current-buffer wbuf
              (let ((inhibit-read-only t)
                    (inhibit-modification-hooks t))
                (erase-buffer)
                (let ((p1 (point)))
                  (insert "Turn 1: Quantum Lattice Protocol specification requires invariant alpha-9.\n\n")
                  (put-text-property p1 (point) 'macher-agent-span-id 1)
                  (put-text-property p1 (point) 'macher-agent-turn-id 1)
                  (put-text-property p1 (point) 'macher-agent-span-kind 'user-prompt)
                  (put-text-property p1 (point) 'macher-agent-wire-chars 140)
                  (put-text-property p1 (point) 'macher-agent-orig-beg m-ob1)
                  (put-text-property p1 (point) 'macher-agent-orig-end m-oe1)
                  (put-text-property p1 (point) 'macher-agent-orig-nonempty t)
                  (put-text-property p1 (point) 'macher-agent-norm-hash h1)
                  (put-text-property p1 (point) 'macher-agent-wire-entries
                                     (list (list :role "user"
                                                 :content "Explain Quantum Lattice Protocol.")
                                           (list :role "assistant"
                                                 :content "Quantum Lattice Protocol specification requires invariant alpha-9."))))
                (let ((p2 (point)))
                  (insert "Turn 2: Latest active prompt discussing UI layout.\n\n")
                  (put-text-property p2 (point) 'macher-agent-span-id 2)
                  (put-text-property p2 (point) 'macher-agent-turn-id 2)
                  (put-text-property p2 (point) 'macher-agent-span-kind 'user-prompt)
                  (put-text-property p2 (point) 'macher-agent-wire-chars 60)
                  (put-text-property p2 (point) 'macher-agent-orig-beg m-ob2)
                  (put-text-property p2 (point) 'macher-agent-orig-end m-oe2)
                  (put-text-property p2 (point) 'macher-agent-orig-nonempty t)
                  (put-text-property p2 (point) 'macher-agent-norm-hash h2)
                  (put-text-property p2 (point) 'macher-agent-wire-entries
                                     (list (list :role "user"
                                                 :content "Latest active prompt discussing UI layout."))))))

            ;; Host protocol routes source buffer & history chars to shadow wire buffer
            (expect (funcall macher-agent-conversation-source-buffer-function orig-buf)
                    :to-be wbuf)
            (expect (funcall macher-agent-history-chars-function orig-buf)
                    :to-equal 200)

            ;; Wire horizon resolution returns :wire-managed t and triggers pre-truncate hook -> Zero-Mem indexing
            (let* ((macher-agent-context-compaction-ratio 0.25)
                   (bounds (funcall macher-agent-horizon-bounds-function orig-buf 120)))
              (expect (plist-get bounds :wire-managed) :to-be t)
              (expect (integerp (plist-get bounds :offset)) :to-be t)
              (expect (> (plist-get bounds :offset) 1) :to-be t)
              ;; Zero-Mem indexed the shadow wire buffer via macher-agent-wire-pre-truncate-hook
              (expect (gethash (buffer-name orig-buf) macher-agent-zero-mem-vector-storage)
                      :not :to-be nil)
              (let ((hz (buffer-local-value 'macher-agent-zero-mem--event-horizon orig-buf)))
                (expect (plist-get hz :wire-managed) :to-be t)
                (expect (plist-get hz :offset) :to-equal (plist-get bounds :offset))))

            ;; Zero-Mem truncate-buffer defers physical deletion of tx-buf because wire manages horizon,
            ;; and Zero-Mem injects search_conversation_history tool + system directive alongside wire
            (with-current-buffer tx-buf
              (erase-buffer)
              (insert "Visible turn 1: Quantum Lattice Protocol summary.\n"
                      "Visible turn 2: Latest active prompt discussing UI layout.\n"
                      (make-string 160 ?x))
              (let* ((before-tx (buffer-string))
                     (small-model (make-symbol "mono03-small-model"))
                     (_ (put small-model :context-window 0.03))
                     (state (make-macher-agent-transmission-state
                             :target-buffer orig-buf
                             :model small-model
                             :tools nil)))
                (macher-agent-zero-mem--pipe-inject-tool state)
                (macher-agent-zero-mem-truncate-buffer state)
                (macher-agent-zero-mem--pipe-inject-directive state)
                (expect (buffer-string) :to-equal before-tx)
                (expect (cl-some (lambda (tl)
                                   (equal (macher-agent-canonical-tool-name tl)
                                          "search_conversation_history"))
                                 (macher-agent-transmission-state-tools state))
                        :to-be-truthy)
                (expect (cl-some (lambda (d)
                                   (string-match-p "search_conversation_history" d))
                                 (macher-agent-transmission-state-directives state))
                        :to-be-truthy)))

            ;; Zero-Mem search recalls archived Turn 1 from the shadow wire buffer
            ;; even after context-window reverts to default while horizon remains pinned
            (let ((recall (with-current-buffer orig-buf
                            (macher-agent-zero-mem-search orig-buf "Quantum Lattice Protocol"))))
              (expect recall :not :to-match "No matches found")
              (expect recall :to-match "Quantum Lattice Protocol specification"))

            ;; Wire clear invalidates Zero-Mem cache cleanly via macher-agent-wire-invalidated-hook
            (macher-agent-wire-clear-buffer orig-buf)
            (expect (gethash (buffer-name orig-buf) macher-agent-zero-mem-vector-storage) :to-be nil)
            (expect (buffer-local-value 'macher-agent-zero-mem--event-horizon orig-buf) :to-be nil))
        (when (buffer-live-p orig-buf)
          (when-let* ((wb (macher-agent-wire-buffer-for orig-buf nil)))
            (when (buffer-live-p wb) (kill-buffer wb)))
          (kill-buffer orig-buf))
        (when (buffer-live-p tx-buf)
          (kill-buffer tx-buf)))))

  ;; --------------------------------------------------------------------------
  ;; MONO-04: macher-agent-sandbox + macher-agent-vfs cooperation
  ;; --------------------------------------------------------------------------
  (it "MONO-04: sandbox PTC scripts execute VFS read_buffer_in_workspace and wait_for_vfs_semaphore cleanly"
    (macher-agent-test-reset-env)
    (macher-agent-install)
    (macher-agent-test-with-git-workspace (_root ctx owner-buf '(("hello.txt" . "hello-world\n")))
      (let* ((read-tool (macher-agent-resolve-tool "read_buffer_in_workspace" nil nil ctx))
             (sem-tool (macher-agent-resolve-tool "wait_for_vfs_semaphore" nil nil ctx))
             (vbuf (get-buffer-create "*mono-vfs-buf*")))
        (unwind-protect
            (progn
              (with-current-buffer vbuf
                (erase-buffer)
                (insert "alpha-line\nbeta-line\n"))
              (with-current-buffer owner-buf
                (macher-agent-vfs-add-buffer-to-scope vbuf)
                (setq-local gptel-tools (list read-tool sem-tool))

                ;; 1. PTC script calls (read-buffer-in-workspace ...)
                (let ((read-res nil))
                  (macher-agent-sandbox-execute-ptc-script
                   "(read-buffer-in-workspace \"*mono-vfs-buf*\")"
                   ctx owner-buf
                   (lambda (res) (setq read-res res))
                   (lambda (err) (setq read-res err)))
                  (macher-agent-test-wait-until (lambda () read-res) 5.0)
                  (expect read-res :to-equal "alpha-line\nbeta-line\n"))

                ;; 2. PTC script suspends on (wait-for-vfs-semaphore ...) and resumes on VFS update
                (let ((sem-calls nil))
                  (macher-agent-sandbox-execute-ptc-script
                   "(wait-for-vfs-semaphore \"mono-gate.txt\")"
                   ctx owner-buf
                   (lambda (res) (push res sem-calls))
                   (lambda (err) (push err sem-calls)))
                  (macher-agent-test-wait-until
                   (lambda () (gethash "mono-gate.txt" macher-agent-locks-watchers))
                   5.0)
                  (macher-agent-vfs-update-context-file ctx "mono-gate.txt" "unlocked-from-vfs\n")
                  (macher-agent-test-wait-until (lambda () sem-calls) 5.0)
                  (expect (length sem-calls) :to-equal 1)
                  (expect (car sem-calls) :to-match "Semaphore unlocked!")
                  (expect (car sem-calls) :to-match "unlocked-from-vfs"))))
          (when (buffer-live-p vbuf)
            (kill-buffer vbuf))))))

  ;; --------------------------------------------------------------------------
  ;; MONO-05: macher-agent-uninstall cleanly tears down all 5 packages
  ;; --------------------------------------------------------------------------
  (it "MONO-05: macher-agent-uninstall cleanly tears down all 5 packages and restores defaults"
    (macher-agent-test-reset-env)
    (macher-agent-install)
    (unwind-protect
        (progn
          (macher-agent-uninstall)

          ;; Core & Wire prompt transforms removed
          (expect (memq #'macher-agent-fsm-hijack-transform
                        (default-value 'gptel-prompt-transform-functions))
                  :to-be nil)
          (expect (memq #'macher-agent-wire-finalize-transform
                        (default-value 'gptel-prompt-transform-functions))
                  :to-be nil)

          ;; All plugin skill directories unregistered
          (let ((zm-skills (macher-agent-monorepo-test--norm-dir (macher-agent-zero-mem-skills-directory)))
                (sbx-skills (macher-agent-monorepo-test--norm-dir (macher-agent-sandbox-skills-directory)))
                (vfs-skills (macher-agent-monorepo-test--norm-dir (macher-agent-vfs-skills-directory))))
            (expect (member zm-skills macher-agent-plugin-skill-directories) :to-be nil)
            (expect (member sbx-skills macher-agent-plugin-skill-directories) :to-be nil)
            (expect (member vfs-skills macher-agent-plugin-skill-directories) :to-be nil))

          ;; Host protocol functions restored to core defaults
          (expect macher-agent-history-chars-function :to-be #'macher-agent-default-history-chars)
          (expect macher-agent-conversation-source-buffer-function :to-be #'identity)
          (expect macher-agent-horizon-bounds-function :to-be nil)
          (expect macher-agent-evaluate-tool-forms-function :to-be #'macher-agent-evaluate-trusted-tool-ast)
          (expect macher-agent-search-backend-function :to-be #'macher-agent-search-glob)
          (expect macher-agent-workspace-read-file-function :to-be nil)
          (expect macher-agent-workspace-list-files-function :to-be nil)
          (expect macher-agent-send-push-turn-function :to-be nil)
          (expect macher-agent-enqueue-push-function :to-be nil)
          (expect macher-agent-consume-prompt-suffix-function :to-be nil)

          ;; Plugin hooks removed
          (expect (memq #'macher-agent-wire--on-fsm-hijack macher-agent-fsm-hijack-hook) :to-be nil)
          (expect (memq #'macher-agent-zero-mem--on-wire-pre-truncate macher-agent-wire-pre-truncate-hook) :to-be nil)
          (expect (memq #'macher-agent-zero-mem--persist-interaction macher-agent-task-flush-hook) :to-be nil)
          (expect (memq #'macher-agent-sandbox--on-apply-payload macher-agent-apply-payload-hook) :to-be nil)
          (expect (memq #'macher-agent-vfs-handle-flush macher-agent-task-flush-hook) :to-be nil)
          (expect (memq #'macher-agent-vfs-auto-sync-context macher-agent-context-sync-hook) :to-be nil)

          ;; Plugin pipeline steps unregistered
          (let ((tx-steps (macher-agent-get-pipeline-steps 'transmission))
                (pc-steps (macher-agent-get-pipeline-steps 'preset-composition))
                (pm-steps (macher-agent-get-pipeline-steps 'payload-merge))
                (cc-steps (macher-agent-get-pipeline-steps 'context-clone)))
            (expect (memq #'macher-agent-zero-mem-truncate-buffer tx-steps) :to-be nil)
            (expect (memq #'macher-agent-sandbox-append-ptc-to-transmission tx-steps) :to-be nil)
            (expect (memq #'macher-agent-vfs--prepare-transmission tx-steps) :to-be nil)
            (expect (memq #'macher-agent-sandbox--inject-preset-ptc-tool pc-steps) :to-be nil)
            (expect (memq #'macher-agent-vfs--wrap-composed-tools pc-steps) :to-be nil)
            (expect (memq #'macher-agent-vfs--merge-payload pm-steps) :to-be nil)
            (expect (memq #'macher-agent-zero-mem--clone-context-step cc-steps) :to-be nil)
            (expect (memq #'macher-agent-sandbox--clone-context-step cc-steps) :to-be nil)
            (expect (memq #'macher-agent-vfs--clone-context-step cc-steps) :to-be nil)))
      ;; Restore clean installed state
      (macher-agent-install)))

  (it "MONO-06: wire context pruning and replace_all immediately synchronise the Zero-Mem graph and live buffer"
    (macher-agent-install)
    (with-temp-buffer
      (markdown-mode)
      (let* ((orig-buf (current-buffer))
             (backend (gptel-make-openai "MONO06-Mock" :stream nil :models '(mock-model)))
             (btype (type-of backend))
             (wbuf (macher-agent-wire-buffer-for orig-buf t))
             (ctx (macher-agent-make-context :id "mono-06" :origin-buffer orig-buf)))
        (setq-local macher-agent-persistent-context ctx)
        (setq-local gptel-backend backend)
        (setq-local macher-agent-wire-backend backend)
        (setq-local macher-agent-wire-turn-counter 2)
        (cl-flet ((add-turn (tid u-txt f-txt)
                    (let (ub ue fb fe)
                      (with-current-buffer orig-buf
                        (goto-char (point-max))
                        (unless (= (point) (point-min)) (insert "\n\n"))
                        (setq ub (set-marker (make-marker) (point) orig-buf))
                        (insert "### " u-txt)
                        (setq ue (set-marker (make-marker) (point) orig-buf))
                        (insert "\n\n")
                        (setq fb (set-marker (make-marker) (point) orig-buf))
                        (insert f-txt)
                        (put-text-property (marker-position fb) (point) 'gptel 'response)
                        (setq fe (set-marker (make-marker) (point) orig-buf)))
                      (let ((p (macher-agent-wire--insert-synthetic-span
                                wbuf (with-current-buffer wbuf (point-max))
                                (concat "### " u-txt) 'user-prompt tid
                                (list (list :role "user" :content u-txt))
                                btype orig-buf ub ue)))
                        (macher-agent-wire--insert-synthetic-span
                         wbuf p f-txt 'model-final tid
                         (list (list :role "assistant" :content f-txt))
                         btype orig-buf fb fe)))))
          (unwind-protect
              (progn
                (add-turn 1 "Secret project ZirconiumPhoenix" "Acknowledged ZirconiumPhoenix.")
                (add-turn 2 "Keep project ObsidianFalcon" "Acknowledged ObsidianFalcon.")
                (cl-flet ((graph-has-p (g needle)
                            (let ((found nil))
                              (maphash (lambda (_k tr)
                                         (when (string-match-p needle (macher-agent-zero-mem-trace-text tr))
                                           (setq found t)))
                                       (macher-agent-zero-mem-graph-traces g))
                              found)))
                  ;; Index initial Zero-Mem graph: both entities present
                  (let ((g1 (macher-agent-zero-mem--get-graph orig-buf ctx)))
                    (expect (macher-agent-zero-mem-graph-p g1) :to-be t)
                    (expect (graph-has-p g1 "ZirconiumPhoenix") :to-be t)
                    (expect (graph-has-p g1 "ObsidianFalcon") :to-be t))
                  ;; Prune turn 1 via edit_context -> Zero-Mem graph immediately drops ZirconiumPhoenix
                  ;; while orig-buf stays strictly display-only and untouched
                  (let ((orig-before (with-current-buffer orig-buf (buffer-string))))
                    (macher-agent-wire-stage-context-edit orig-buf '(1))
                    (macher-agent-wire-apply-pending-context-edits orig-buf)
                    (expect (with-current-buffer orig-buf (buffer-string)) :to-equal orig-before))
                  (let ((g2 (gethash (buffer-name orig-buf) macher-agent-zero-mem-vector-storage)))
                    (expect (macher-agent-zero-mem-graph-p g2) :to-be t)
                    (expect (graph-has-p g2 "ZirconiumPhoenix") :to-be nil)
                    (expect (graph-has-p g2 "ObsidianFalcon") :to-be t))
                  ;; Full replace_all -> replaces both orig-buf and Zero-Mem graph with the distilled summary
                  (macher-agent-wire-stage-context-edit orig-buf nil nil nil "Summary: EmeraldKestrel only.")
                  (macher-agent-wire-apply-pending-context-edits orig-buf)
                  (let ((live-after-ra (with-current-buffer orig-buf
                                         (buffer-substring-no-properties (point-min) (point-max)))))
                    (expect live-after-ra :to-equal "### [Compacted Context]\n\nSummary: EmeraldKestrel only.\n\n### ")
                    (expect live-after-ra :not :to-match "ObsidianFalcon"))
                  (let ((g3 (gethash (buffer-name orig-buf) macher-agent-zero-mem-vector-storage)))
                    (expect (macher-agent-zero-mem-graph-p g3) :to-be t)
                    (expect (graph-has-p g3 "ObsidianFalcon") :to-be nil)
                    (expect (graph-has-p g3 "EmeraldKestrel") :to-be t))))
            (macher-agent-zero-mem-clear orig-buf t)
            (macher-agent-wire-clear-buffer orig-buf))))))

  (it "MONO-07: end-to-end 10s async CLI handoff parks Root and fires wire-only push reply above unsent user draft"
    (macher-agent-test-reset-env)
    (macher-agent-test-with-git-workspace (_root ctx root-buf)
      (let* ((openai (gptel-make-openai "Mono07-OpenAI" :stream nil :models '(gpt-4o)))
             (macher-agent-async-handoff-timeout 0.05)
             (handoff-notice nil)
             (captured-msgs nil)
             (push-finished nil))
        (with-current-buffer root-buf
          (markdown-mode)
          (setq-local gptel-mode t)
          (setq-local gptel-backend openai)
          (setq-local gptel-model 'gpt-4o)
          (setq-local gptel-stream nil)
          (setq-local gptel-use-curl nil)
          (setq-local macher-agent-wire-backend openai)
          (macher-agent-setup-gptel-buffer)
          (erase-buffer)
          (insert "### Run slow check\n\nI started the check.\n")
          (put-text-property (save-excursion (goto-char (point-min)) (search-forward "I started") (match-beginning 0))
                             (point-max) 'gptel 'response)
          (let ((wbuf (macher-agent-wire-buffer-for root-buf t))
                (ub (set-marker (make-marker) (point-min) root-buf))
                (ue (set-marker (make-marker) (+ (point-min) 18) root-buf))
                (fb (set-marker (make-marker) (+ (point-min) 20) root-buf))
                (fe (set-marker (make-marker) (point-max) root-buf)))
            (let ((p (macher-agent-wire--insert-synthetic-span
                      wbuf (with-current-buffer wbuf (point-min))
                      "### Run slow check" 'user-prompt 1
                      (list (list :role "user" :content "Run slow check"))
                      (type-of openai) root-buf ub ue)))
              (macher-agent-wire--insert-synthetic-span
               wbuf p "I started the check." 'model-final 1
               (list (list :role "assistant" :content "I started the check."))
               (type-of openai) root-buf fb fe)))
          (setq-local macher-agent-wire-turn-counter 1)
          ;; User begins typing a new unsent draft at the bottom of root-buf
          (goto-char (point-max))
          (insert "\n### My unsent follow-up draft")
          ;; Launch a hydrated CLI exceeding the 50ms sync window while Root is active
          (let ((fake-fsm (gptel-make-fsm :state 'TOOL :info (list :buffer root-buf))))
            (setq-local macher-agent-active-fsm fake-fsm)
            (macher-agent-unit-set-state root-buf 'running)
            (macher-agent-sandbox-run-cli
             '("sh" "-c" "sleep 0.25 && echo MONO07_ASYNC_OK")
             (lambda (res) (setq handoff-notice res))
             :context ctx
             :handoff t
             :handoff-timeout 0.05))
          (macher-agent-test-wait-until (lambda () handoff-notice) 3.0)
          (expect handoff-notice :to-match "\\[ASYNC HANDOFF\\]")
          ;; Root finishes current turn and parks awaiting detached CLI
          (setq-local macher-agent-active-fsm nil)
          (macher-agent-unit-on-turn-end root-buf 'DONE)
          (expect (macher-agent-unit-state-of root-buf) :to-equal 'parked)
          ;; Stub transport for the automatic wire-only push continuation turn
          (let ((mock-send
                 (lambda (fsm &optional callback)
                   (let* ((info (gptel-fsm-info fsm))
                          (cb (or callback (plist-get info :callback)))
                          (data (plist-get info :data)))
                     (setq captured-msgs (macher-agent-existing-prompts-from-data data))
                     (funcall cb "Async check passed!" info)
                     (gptel--fsm-transition fsm 'DONE)
                     (setq push-finished t)))))
            (cl-letf (((symbol-function 'gptel--url-get-response) mock-send)
                      ((symbol-function 'gptel-curl-get-response) mock-send))
              (macher-agent-test-wait-until (lambda () push-finished) 5.0)))
          ;; Push turn delivered MONO07_ASYNC_OK over the wire without putting it in orig_buf
          (expect (cl-some (lambda (m)
                             (and (stringp (plist-get m :content))
                                  (string-match-p "MONO07_ASYNC_OK" (plist-get m :content))))
                           captured-msgs)
                  :to-be-truthy)
          ;; Reply landed ABOVE the unsent draft, draft is preserved intact, no system prompt leaked into orig_buf
          (let ((buf-str (buffer-string)))
            (expect buf-str :to-match "Async check passed!")
            (expect buf-str :to-match "### My unsent follow-up draft")
            (expect buf-str :not :to-match "SYSTEM ASYNC COMPLETION")
            (expect (string-match-p "Async check passed!" buf-str)
                    :to-be-less-than
                    (string-match-p "### My unsent follow-up draft" buf-str)))))))

  (it "MONO-08: wire-only async push preserves inline @plan PTC delegation tools under ptc-only + elisp-shims"
    (macher-agent-test-reset-env)
    (macher-agent-test-with-git-workspace (_root ctx root-buf)
      (let* ((openai (gptel-make-openai "Mono08-OpenAI"
                       :host "mock.local"
                       :stream nil
                       :endpoint "/v1/chat/completions"
                       :models '((mock-gpt :capabilities (tool-use) :context-window 128))))
             (macher-agent-sandbox-ptc-only t)
             (macher-agent-vfs-elisp-shims-mode t)
             (macher-agent-async-handoff-timeout 0.05)
             (base-tool (gptel-make-tool
                         :name "mono08_base_tool"
                         :description "Baseline"
                         :category "test"
                         :function (lambda () "ok")))
             (push-ptc-prims nil)
             (push-inline-skills nil)
             (push-finished nil)
             (root-turns 0))
        (with-current-buffer root-buf
          (markdown-mode)
          (setq-local gptel-backend openai)
          (setq-local gptel-model 'mock-gpt)
          (setq-local gptel-stream nil)
          (setq-local gptel-use-curl nil)
          (setq-local gptel-use-tools t)
          (setq-local gptel-confirm-tool-calls nil)
          (setq-local gptel-tools (list base-tool))
          (gptel-mode 1)
          (macher-agent-mode 1)
          (macher-agent-refresh-skills-and-tools ctx)
          (let ((mock-send
                 (lambda (fsm &optional callback)
                   (let* ((info (gptel-fsm-info fsm))
                          (buf (plist-get info :buffer))
                          (cb (or callback (plist-get info :callback))))
                     (if (eq buf root-buf)
                         (progn
                           (setq root-turns (1+ root-turns))
                           (cond
                            ((= root-turns 1)
                             (let ((tcs (vector
                                         (list :id "call_m8_1"
                                               :type "function"
                                               :function (list :name "ptc_execution"
                                                               :arguments (gptel--json-encode
                                                                           (list :script "(delegate-tasks-to-subagents (vector (list :buffer_name \"*m8-slow*\" :instructions \"Slow work\")))")))))))
                               (gptel--parse-response openai (list :choices (vector (list :message (list :role "assistant" :content :null :tool_calls tcs)))) info)
                               (run-at-time 0.01 nil (lambda ()
                                                       (gptel--fsm-transition fsm)
                                                       (gptel--fsm-transition fsm)))))
                            ((= root-turns 2)
                             ;; After [ASYNC HANDOFF], Root parks
                             (run-at-time 0.01 nil (lambda ()
                                                     (gptel--fsm-transition fsm)
                                                     (funcall cb "Waiting for slow worker..." info)
                                                     (gptel--fsm-transition fsm))))
                            (t
                             ;; Push continuation turn: capture preserved inline skills & PTC primitives!
                             (setq push-inline-skills (plist-get info :inline-skills))
                             (setq push-ptc-prims (plist-get info :ptc-primitives))
                             (run-at-time 0.01 nil (lambda ()
                                                     (gptel--fsm-transition fsm)
                                                     (funcall cb "Push continuation complete." info)
                                                     (gptel--fsm-transition fsm)
                                                     (setq push-finished t))))))
                       ;; Slow subagent finishes after 0.25s (> 50ms sync handoff) via ptc_execution
                       (run-at-time 0.25 nil
                                    (lambda ()
                                      (let ((tcs (vector
                                                  (list :id "call_m8_sub"
                                                        :type "function"
                                                        :function (list :name "ptc_execution"
                                                                        :arguments (gptel--json-encode
                                                                                    (list :script "(submit-task-result \"M8_SLOW_DONE\")")))))))
                                        (gptel--parse-response openai (list :choices (vector (list :message (list :role "assistant" :content :null :tool_calls tcs)))) info)
                                        (gptel--fsm-transition fsm)
                                        (gptel--fsm-transition fsm)))))))))
            (cl-letf (((symbol-function 'gptel--url-get-response) mock-send)
                      ((symbol-function 'gptel-curl-get-response) mock-send))
              (erase-buffer)
              (insert "### @plan run slow delegation")
              (goto-char (point-max))
              (gptel-send)
              (macher-agent-test-wait-until
               (lambda () (and push-finished (eq (macher-agent-unit-state-of root-buf) 'idle)))
               8.0)))
          (expect push-inline-skills :to-equal '(plan))
          (expect (member "delegate_tasks_to_subagents" push-ptc-prims) :to-be-truthy)
          (expect (member "spawn_subagent" push-ptc-prims) :to-be-truthy)
          (expect (macher-agent-unit-in-flight-inline-skills (macher-agent-unit-ensure root-buf))
                  :to-be nil))))))

(provide 'test-monorepo-integration)
;;; test-monorepo-integration.el ends here
