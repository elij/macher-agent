;;; macher-agent-orchestration.el --- Orchestration -*- lexical-binding: t; -*-

;;; Commentary:

;; Interactive orchestration commands and preset composition for Macher Agent.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'generator)
(require 'macher-agent-core)
(require 'macher-agent-gptel)
(require 'macher-agent-tools)
(require 'macher-agent-presets)

(defvar gptel--preset)
(defvar gptel--known-presets)
(defvar gptel--known-tools)
(defvar gptel-directives)
(defvar gptel-include-reasoning)
(defvar gptel-include-tool-results)
(defvar gptel--request-alist)
(defvar gptel--fsm-last)

(defvar macher-agent-submit-task-result-tool nil
  "Store the tool object for task result submission.")

(defvar macher-agent-task-registry (make-hash-table :test 'equal)
  "Global registry mapping Task IDs to their originating buffer names.")

(defun macher-agent-generate-uuid ()
  "Generate a unique task identifier string."
  (let ((id (if (fboundp 'org-id-uuid)
                (org-id-uuid)
              (format "%04x%04x-%04x-%04x"
                      (random #xffff) (random #xffff) (random #xffff) (random #xffff)))))
    (if (string-prefix-p "task-" id)
        id
      (format "task-%s" id))))

(defun macher-agent--resolve-unique-task-id (raw-task-id)
  "Ensure RAW-TASK-ID is non-empty and unique among active task callbacks."
  (if (or (null raw-task-id)
          (and (stringp raw-task-id) (string-empty-p raw-task-id))
          (macher-agent-get-task-callback raw-task-id))
      (let ((gen (macher-agent-generate-uuid)))
        (while (macher-agent-get-task-callback gen)
          (setq gen (macher-agent-generate-uuid)))
        gen)
    raw-task-id))

(defun macher-agent-a2a--extract-parent-buffer (shared)
  "Extract parent buffer from SHARED state structure."
  (when shared (plist-get shared :parent-buffer)))

(defun macher-agent-a2a--extract-parent-context (shared &optional parent-buf)
  "Extract parent context from SHARED state or PARENT-BUF."
  (when shared
    (or (let ((ctx (plist-get shared :parent-context)))
          (when (macher-agent-valid-context-p ctx)
            ctx))
        (let ((p-buf (or parent-buf (macher-agent-a2a--extract-parent-buffer shared))))
          (macher-agent-resolve-context p-buf)))))

(defvar macher-agent-a2a-pipeline-functions
  '(macher-agent-a2a-pipe--validate-routing
    macher-agent-a2a-pipe--acquire-target
    macher-agent-a2a-pipe--register-ownership
    macher-agent-a2a-pipe--route-instructions
    macher-agent-a2a-pipe--bind-closure
    macher-agent-a2a-pipe--transmit)
  "Chained reducer pipeline to construct and execute an A2A sub-agent.")

(defun macher-agent-a2a-dispatch (send-message-payloads final-callback &optional parent-ctx-override)
  "Dispatch pre-normalised A2A SEND-MESSAGE-PAYLOADS.
Invokes FINAL-CALLBACK with aggregated results, using optional
PARENT-CTX-OVERRIDE."
  (when final-callback
    (cl-check-type final-callback function))
  (let* ((parent-ctx (if (macher-agent-valid-context-p parent-ctx-override)
                         parent-ctx-override
                       (macher-agent-resolve-context (current-buffer))))
         (payloads-list (if (vectorp send-message-payloads)
                            (append send-message-payloads nil)
                          send-message-payloads))
         (total (length payloads-list))
         (shared-state (list :results (make-hash-table :test 'equal)
                             :total total
                             :final-callback final-callback
                             :parent-buffer (current-buffer)
                             :parent-context parent-ctx
                             :original-payloads payloads-list)))
    (if (= total 0)
        (when final-callback
          (funcall final-callback []))
      (let ((seen-targets nil)
            (duplicate-found nil))
        (dolist (msg payloads-list)
          (let* ((tt (when (macher-agent-transit-payload-p msg)
                       (macher-agent-transit-payload-transit-type msg)))
                 (tp (when (macher-agent-transit-payload-p msg)
                       (macher-agent-transit-payload-type msg)))
                 (is-delegation (or (memq tt '(:task-delegation :subagent-execution :root-to-subagent))
                                    (memq tp '(TASK_DELEGATION SUBAGENT_EXECUTION :task-delegation :subagent-execution))))
                 (meta (when (macher-agent-transit-payload-p msg)
                         (macher-agent-transit-payload-metadata msg)))
                 (raw-target (when (macher-agent-transit-payload-p msg)
                               (or (plist-get meta :buffer_name)
                                   (macher-agent-transit-payload-target-buffer msg))))
                 (target-name (when raw-target (macher-agent-resolve-buffer-name raw-target))))
            (when (and is-delegation target-name)
              (if (member target-name seen-targets)
                  (setq duplicate-found t)
                (push target-name seen-targets)))))
        (if duplicate-found
            (when final-callback
              (funcall final-callback "ERROR: Duplicate target buffer in sub-agent batch."))
          (dolist (msg payloads-list)
            (let ((tid (macher-agent-transit-payload-task-id msg)))
              (unless (and tid (stringp tid) (not (string-empty-p tid)))
                (error "STRICT CONTRACT VIOLATION: Payload missing required task-id"))
              (if (eq (macher-agent-transit-payload-type msg) 'ARTIFACT_UPDATE)
                  (let ((cb (macher-agent-pop-task-callback tid)))
                    (if (functionp cb)
                        (funcall cb msg)
                      (error "STRICT CONTRACT VIOLATION: Unknown or non-waiting task-id '%s'" tid)))
                (let* ((initial-state (list :a2a-msg msg
                                            :shared-state shared-state
                                            :child-buf nil))
                       (final-pipe-state
                        (condition-case pipe-err
                            (seq-reduce (lambda (state pipe-fn)
                                          (if (functionp pipe-fn) (funcall pipe-fn state) state))
                                        macher-agent-a2a-pipeline-functions
                                        initial-state)
                          (error
                           (list :error-payload
                                 (list :status 'error
                                       :error (format "ERROR: %s" (error-message-string pipe-err))
                                       :task-id tid)))))
                       (err-payload (plist-get final-pipe-state :error-payload)))
                  (when err-payload
                    (let ((parent-buf (macher-agent-a2a--extract-parent-buffer shared-state)))
                      (macher-agent--aggregate-a2a-results
                       tid err-payload
                       (plist-get shared-state :results)
                       total
                       (plist-get shared-state :original-payloads)
                       final-callback
                       (or (and (bufferp parent-buf) (buffer-live-p parent-buf) parent-buf)
                           (current-buffer))))))))))))))

(defun macher-agent--install-subagent-hooks ()
  "Register local `gptel' hooks for the current sub-agent buffer."
  (remove-hook 'gptel-prompt-transform-functions #'macher-agent-sync-prompt-transformer t)
  (add-hook 'gptel-prompt-transform-functions #'macher-agent-sync-prompt-transformer nil t)
  (add-hook 'gptel-pre-tool-call-functions #'macher-agent-enforce-tool-scope nil t)
  (add-hook 'gptel-post-response-functions #'macher-agent-unit-post-response nil t))

(defun macher-agent--configure-subagent-buffer (buf parent-buf &optional target-dir)
  "Configure `gptel-mode', parent settings, and hooks on sub-agent BUF.
Inherits model and preset tables from PARENT-BUF and sets TARGET-DIR."
  (with-current-buffer buf
    (unless (derived-mode-p 'markdown-mode 'org-mode)
      (if (fboundp 'markdown-mode)
          (markdown-mode)
        (when (eq major-mode 'fundamental-mode)
          (text-mode))))
    (setq-local macher-agent-is-workspace t)
    (setq-local gptel-stream nil)
    (when target-dir
      (setq-local default-directory (file-name-as-directory target-dir)))
    (when (and (fboundp 'gptel-mode) (not (bound-and-true-p gptel-mode)))
      (gptel-mode 1))
    (when (and (bufferp parent-buf) (buffer-live-p parent-buf) (not (eq parent-buf buf)))
      (dolist (var '(gptel-model gptel-backend gptel-temperature gptel-max-tokens
                     gptel--known-presets gptel--known-tools gptel-directives))
        (set (make-local-variable var) (buffer-local-value var parent-buf)))
      (dolist (var '(gptel-include-reasoning gptel-include-tool-results))
        (when (local-variable-p var parent-buf)
          (set (make-local-variable var) (buffer-local-value var parent-buf)))))
    (when (bound-and-true-p gptel-mode)
      (macher-agent--install-subagent-hooks))))

(defun macher-agent--normalize-lifetime (raw)
  "Normalise RAW lifetime spec into symbol `task', `parent-turn', or nil."
  (when raw
    (let ((s (downcase (replace-regexp-in-string
                        "_" "-"
                        (cond ((stringp raw) raw)
                              ((symbolp raw) (symbol-name raw))
                              (t (format "%s" raw)))))))
      (cond
       ((member s '("parent-turn" "parent" "turn" "sticky" "workflow" "reuse"))
        'parent-turn)
       ((member s '("task" "ephemeral" "one-shot" "once"))
        'task)
       (t nil)))))

(defun macher-agent-init-subagent-state (buf _task-id meta parent-ctx &optional skip-clone skip-peer-sync)
  "Initialise BUF state mapped to PARENT-CTX.
When `:background' is non-nil in META, leaves window focus in caller.
When SKIP-CLONE is non-nil, preserves existing context in BUF.
When SKIP-PEER-SYNC is non-nil, skips baseline sync after a fresh clone."
  (cl-check-type parent-ctx macher-agent-context)
  (with-current-buffer buf
    (let* ((existing-u (and (macher-agent-unit-p macher-agent-unit) macher-agent-unit))
           (existing-lc (when existing-u (macher-agent-unit-lifecycle existing-u)))
           (req-lifetime (macher-agent--normalize-lifetime (plist-get meta :lifetime)))
           (explicit-non-ephem (and (listp meta)
                                    (plist-member meta :ephemeral)
                                    (null (plist-get meta :ephemeral))))
           (effective-lifecycle
            (cond
             ((eq existing-lc 'session) 'session)
             (req-lifetime req-lifetime)
             ((eq existing-lc 'parent-turn) 'parent-turn)
             (explicit-non-ephem 'session)
             (t 'task)))
           (p-buf (or (macher-agent-context-owner-buffer parent-ctx)
                      (macher-agent-context-origin-buffer parent-ctx))))
      (setq-local macher-agent-suppress-patch
                  (if (plist-member meta :suppress-patch)
                      (plist-get meta :suppress-patch)
                    t))
      (setq-local macher-agent-staged-submission nil)
      (setq-local macher-agent-turn-submission-delivered nil)
      (unless skip-clone
        (kill-local-variable 'gptel--request-params)
        (setq-local macher-agent-preset-request-params nil))
      (if (and (fboundp 'gptel-mode) (not (bound-and-true-p gptel-mode)))
          (macher-agent--configure-subagent-buffer
           buf p-buf (macher-agent-context-project-root parent-ctx))
        (when (bound-and-true-p gptel-mode)
          (macher-agent--install-subagent-hooks)))
      (when-let* ((v (plist-get meta :presets)))
        (let ((preset-list (if (vectorp v) (append v nil) (ensure-list v))))
          (setq-local macher-agent-presets preset-list)
          (if (not skip-clone)
              (macher-agent-apply-preset preset-list)
            (let* ((primary (macher-agent-primary-preset-symbol preset-list parent-ctx buf))
                   (spec (when primary
                           (macher-agent-lookup-skill-spec primary parent-ctx buf))))
              (if (and primary
                       (not (plist-get spec :is-command))
                       (or (alist-get primary (bound-and-true-p gptel--known-presets))
                           (and (fboundp 'gptel-get-preset)
                                (ignore-errors (gptel-get-preset primary)))))
                  (setq-local gptel--preset primary)
                (setq-local gptel--preset nil))))))
      (if (and skip-clone (macher-agent-valid-context-p macher-agent-persistent-context))
          (unless skip-peer-sync
            (run-hook-with-args 'macher-agent-peer-sync-hook parent-ctx macher-agent-persistent-context))
        (let ((cloned (macher-agent-clone-context parent-ctx)))
          (when (and p-buf (not (eq p-buf buf)))
            (setf (macher-agent-context-parent-buffer cloned) p-buf))
          (setf (macher-agent-context-owner-buffer cloned) buf)
          (setq-local macher-agent-persistent-context cloned)))
      (when (macher-agent-valid-context-p macher-agent-persistent-context)
        (setf (macher-agent-session-owner-buffer
               (macher-agent-context-session macher-agent-persistent-context))
              buf))
      (macher-agent-unit-set-lifecycle buf effective-lifecycle p-buf)
      (macher-agent-unit-set-state buf 'running)
      (unless (plist-get meta :background)
        (macher-agent-ui-show buf)))))

(defun macher-agent-unit--ancestor-p (candidate buf)
  "Return non-nil when CANDIDATE buffer is an owner ancestor of BUF."
  (when (and (bufferp candidate) (buffer-live-p candidate)
             (bufferp buf) (buffer-live-p buf))
    (let ((cur buf)
          (visited (list buf))
          (found nil))
      (while (and cur (buffer-live-p cur) (not found))
        (let* ((u (buffer-local-value 'macher-agent-unit cur))
               (parent (or (and (macher-agent-unit-p u) (macher-agent-unit-owner u))
                           (when-let* ((ctx (buffer-local-value 'macher-agent-persistent-context cur))
                                       ((macher-agent-context-p ctx)))
                             (macher-agent-context-parent-buffer ctx)))))
          (cond
           ((not (and (bufferp parent) (buffer-live-p parent)))
            (setq cur nil))
           ((eq parent candidate)
            (setq found t))
           ((memq parent visited)
            (setq cur nil))
           (t
            (push parent visited)
            (setq cur parent)))))
      found)))

(defun macher-agent-a2a-pipe--validate-routing (state)
  "Validate message routing in STATE and prevent circular or busy loops."
  (let* ((msg (plist-get state :a2a-msg))
         (task-id (macher-agent-transit-payload-task-id msg))
         (transit-type (macher-agent-transit-payload-transit-type msg))
         (msg-type (macher-agent-transit-payload-type msg))
         (meta (macher-agent-transit-payload-metadata msg))
         (buf-name (macher-agent-resolve-buffer-name
                    (or (plist-get meta :buffer_name)
                        (macher-agent-transit-payload-target-buffer msg))))
         (shared (plist-get state :shared-state))
         (parent-buf (plist-get shared :parent-buffer))
         (originator-name (macher-agent-resolve-buffer-name parent-buf))
         (is-delegation (or (memq transit-type '(:task-delegation :subagent-execution :root-to-subagent))
                            (memq msg-type '(TASK_DELEGATION SUBAGENT_EXECUTION :task-delegation :subagent-execution))))
         (target-buf (when buf-name (get-buffer buf-name))))
    (setq state (plist-put state :target-name buf-name))
    (setq state (plist-put state :originator-name originator-name))
    (cond
     ((or (and buf-name originator-name (equal buf-name originator-name))
          (and is-delegation target-buf (buffer-live-p target-buf)
               (macher-agent-unit--ancestor-p target-buf parent-buf)))
      (plist-put state :error-payload
                 (list :status 'error :error "Circular routing detected" :task-id task-id)))
     ((and (eq transit-type :peer-to-peer)
           target-buf
           (buffer-live-p target-buf)
           (memq (macher-agent-unit-state-of target-buf) '(disposed deactivating)))
      (plist-put state :error-payload
                 (list :status 'error
                       :error "ERROR: Target peer buffer is deactivating or disposed."
                       :task-id task-id)))
     ((and is-delegation
           target-buf
           (buffer-live-p target-buf)
           (macher-agent-unit-disposed-p target-buf))
      (plist-put state :error-payload
                 (list :status 'error
                       :error "ERROR: Target sub-agent buffer is disposed and awaiting reap."
                       :task-id task-id)))
     ((and is-delegation
           target-buf
           (buffer-live-p target-buf)
           (let* ((u (buffer-local-value 'macher-agent-unit target-buf))
                  (u-state (when (macher-agent-unit-p u) (macher-agent-unit-state u)))
                  (ctx (buffer-local-value 'macher-agent-persistent-context target-buf))
                  (session (when (macher-agent-context-p ctx) (macher-agent-context-session ctx)))
                  (sess-state (when session (macher-agent-session-state session)))
                  (active-fsm (buffer-local-value 'macher-agent-active-fsm target-buf))
                  (wake-cb (macher-agent-get-wake-callback buf-name)))
             (and (or (memq u-state '(running sync-batch sync-cli parked waiting-msg deactivating))
                      (eq sess-state :running)
                      active-fsm)
                  (not wake-cb))))
      (plist-put state :error-payload
                 (list :status 'error
                       :error "ERROR: Target sub-agent buffer is already busy running a task."
                       :task-id task-id)))
     (t state))))

(defun macher-agent-a2a-pipe--acquire-target (state)
  "Acquire target buffer or spawn a new sub-agent buffer for STATE."
  (if (plist-get state :error-payload)
      state
    (let* ((msg (plist-get state :a2a-msg))
           (meta (macher-agent-transit-payload-metadata msg))
           (task-id (macher-agent-transit-payload-task-id msg))
           (transit-type (macher-agent-transit-payload-transit-type msg))
           (raw-buf (when meta (plist-get meta :buffer_name)))
           (presets (when meta (plist-get meta :presets)))
           (buf-name (plist-get state :target-name))
           (shared (plist-get state :shared-state))
           (parent-buf (macher-agent-a2a--extract-parent-buffer shared))
           (parent-ctx (or (let ((c (macher-agent-transit-payload-parent-context msg)))
                             (when (macher-agent-valid-context-p c) c))
                           (let ((c (macher-agent-transit-payload-target-context msg)))
                             (when (macher-agent-valid-context-p c) c))
                           (macher-agent-a2a--extract-parent-context shared parent-buf)))
           (existing-buf (cond
                          ((and (bufferp raw-buf) (buffer-live-p raw-buf)) raw-buf)
                          ((and buf-name (stringp buf-name)) (get-buffer buf-name))
                          (t nil))))
      (if (and existing-buf (buffer-live-p existing-buf))
          (let* ((has-wake-cb (macher-agent-get-wake-callback (buffer-name existing-buf)))
                 (req-lifetime (macher-agent--normalize-lifetime
                                (and (listp meta) (plist-get meta :lifetime))))
                 (existing-u (buffer-local-value 'macher-agent-unit existing-buf))
                 (existing-lc (when (macher-agent-unit-p existing-u)
                                (macher-agent-unit-lifecycle existing-u)))
                 (sticky-parent-turn (or (eq req-lifetime 'parent-turn)
                                         (and (null req-lifetime)
                                              (eq existing-lc 'parent-turn))))
                 (keep-ctx (with-current-buffer existing-buf
                             (and (macher-agent-valid-context-p macher-agent-persistent-context)
                                  (or (eq existing-lc 'session)
                                      sticky-parent-turn
                                      (eq existing-lc 'parent-turn)))))
                 (effective-meta
                  (cond
                   ((and (eq existing-lc 'session) (listp meta))
                    (plist-put (copy-sequence meta) :ephemeral nil))
                   ((and sticky-parent-turn (listp meta))
                    (let ((m (copy-sequence meta)))
                      (setq m (plist-put m :ephemeral nil))
                      (plist-put m :lifetime 'parent-turn)))
                   (t meta))))
            (when (and (not (eq effective-meta meta))
                       (macher-agent-transit-payload-p msg))
              (setf (macher-agent-transit-payload-metadata msg) effective-meta))
            (unless (or has-wake-cb (eq transit-type :peer-to-peer))
              (when parent-ctx
                (macher-agent-init-subagent-state existing-buf task-id effective-meta parent-ctx keep-ctx))
              (when-let* ((bref (and (listp effective-meta) (plist-get effective-meta :batch-ref))))
                (setf (macher-agent-unit-batch-ref (macher-agent-unit-ensure existing-buf)) bref)))
            (when (eq transit-type :peer-to-peer)
              (let ((target-ctx (buffer-local-value 'macher-agent-persistent-context existing-buf)))
                (when (and (macher-agent-valid-context-p parent-ctx)
                           (macher-agent-valid-context-p target-ctx))
                  (run-hook-with-args 'macher-agent-peer-sync-hook parent-ctx target-ctx))))
            (plist-put state :child-buf existing-buf))
        (if (and (not (eq transit-type :peer-to-peer))
                 (stringp buf-name)
                 (not (string-empty-p buf-name)))
            (condition-case _err
                (let ((child-buf (macher-agent-add-subagent buf-name presets parent-buf nil parent-ctx)))
                  (when parent-ctx
                    (macher-agent-init-subagent-state child-buf task-id meta parent-ctx t t))
                  (when-let* ((bref (and (listp meta) (plist-get meta :batch-ref))))
                    (setf (macher-agent-unit-batch-ref (macher-agent-unit-ensure child-buf)) bref))
                  (plist-put state :child-buf child-buf))
              (error
               (plist-put state :error-payload
                          (list :status 'error
                                :error (format "ERROR: Sub-agent buffer '%s' not found." buf-name)
                                :buffer-name buf-name
                                :task-id task-id))))
          (plist-put state :error-payload
                     (list :status 'error
                           :error (format "ERROR: Sub-agent buffer '%s' not found." buf-name)
                           :buffer-name buf-name
                           :task-id task-id)))))))

(defun macher-agent-a2a-pipe--register-ownership (state)
  "Register hierarchical ownership paths for STATE in global registries."
  (if (or (plist-get state :error-payload)
          (null (plist-get state :child-buf))
          (null (plist-get state :originator-name)))
      state
    (let* ((msg (plist-get state :a2a-msg))
           (transit-type (macher-agent-transit-payload-transit-type msg))
           (task-id (macher-agent-transit-payload-task-id msg))
           (originator-name (plist-get state :originator-name))
           (child-buf (plist-get state :child-buf))
           (child-name (buffer-name child-buf))
           (has-wake-cb (macher-agent-get-wake-callback child-name))
           (shared (plist-get state :shared-state))
           (parent-buf (macher-agent-a2a--extract-parent-buffer shared)))
      (unless (or has-wake-cb (eq transit-type :peer-to-peer))
        (when task-id
          (puthash task-id originator-name macher-agent-task-registry))
        (let* ((ws-root (or (when-let* ((pctx (macher-agent-resolve-context parent-buf)))
                              (macher-agent-context-project-root pctx))
                            (when-let* ((cctx (macher-agent-resolve-context child-buf)))
                              (macher-agent-context-project-root cctx))))
               (scoped-key (when (and ws-root originator-name)
                             (format "%s::%s" (expand-file-name ws-root) originator-name)))
               (current-list (gethash originator-name macher-agent-a2a-ownership nil)))
          (puthash originator-name
                   (if (member child-name current-list)
                       current-list
                     (cons child-name current-list))
                   macher-agent-a2a-ownership)
          (when scoped-key
            (let ((scoped-list (gethash scoped-key macher-agent-a2a-ownership nil)))
              (puthash scoped-key
                       (if (member child-name scoped-list)
                           scoped-list
                         (cons child-name scoped-list))
                       macher-agent-a2a-ownership)))))
      state)))

(defun macher-agent--aggregate-a2a-results (task-id msg-body results total original-payloads final-callback parent-buf)
  "Store MSG-BODY for TASK-ID in RESULTS and invoke FINAL-CALLBACK.
Once TOTAL entries from ORIGINAL-PAYLOADS arrive, executes
FINAL-CALLBACK inside live PARENT-BUF."
  (cl-check-type parent-buf buffer)
  (when final-callback
    (cl-check-type final-callback function))
  (puthash task-id msg-body results)
  (when (and (= (hash-table-count results) total)
             (not (gethash '*completed* results)))
    (let ((ordered-results
           (mapcar (lambda (p)
                     (let ((p-tid (or (when (macher-agent-transit-payload-p p)
                                        (macher-agent-transit-payload-task-id p))
                                      task-id)))
                       (gethash p-tid results)))
                   original-payloads)))
      (puthash '*completed* t results)
      (when final-callback
        (if (buffer-live-p parent-buf)
            (with-current-buffer parent-buf
              (funcall final-callback (vconcat ordered-results)))
          (funcall final-callback (vconcat ordered-results)))))))

(defun macher-agent-a2a-pipe--route-instructions (state)
  "Route payload instructions in STATE or intercept suspended buffers."
  (let* ((msg (plist-get state :a2a-msg))
         (raw-task-id (or (when (macher-agent-transit-payload-p msg)
                            (macher-agent-transit-payload-task-id msg))
                          (when (listp msg) (plist-get msg :task-id))
                          (bound-and-true-p macher-agent-current-task-id)
                          (macher-agent-generate-uuid)))
         (task-id (macher-agent--resolve-unique-task-id raw-task-id))
         (transit-type (when (macher-agent-transit-payload-p msg)
                         (macher-agent-transit-payload-transit-type msg)))
         (shared (plist-get state :shared-state))
         (results (plist-get shared :results))
         (parent-buf (macher-agent-a2a--extract-parent-buffer shared))
         (total (or (plist-get shared :total) 1))
         (final-callback (plist-get shared :final-callback))
         (original-payloads (plist-get shared :original-payloads))
         (child-buf (plist-get state :child-buf))
         (meta (when (macher-agent-transit-payload-p msg)
                 (macher-agent-transit-payload-metadata msg)))
         (sender-name (or (and (listp meta) (plist-get meta :sender-name))
                          (plist-get state :originator-name)))
         (msg-payload (if (macher-agent-transit-payload-p msg)
                          (macher-agent-transit-payload-payload msg)
                        (plist-get msg :payload)))
         (instructions (if (listp msg-payload) (plist-get msg-payload :instructions) msg-payload))
         (wake-cb (or (plist-get state :wake-cb)
                      (and child-buf (buffer-live-p child-buf)
                           (macher-agent-get-wake-callback (buffer-name child-buf)))))
         (err-payload (plist-get state :error-payload)))
    (when (and (macher-agent-transit-payload-p msg)
               (not (equal task-id (macher-agent-transit-payload-task-id msg))))
      (setf (macher-agent-transit-payload-task-id msg) task-id)
      (setq state (plist-put state :a2a-msg msg)))
    (cond
     (err-payload
      (macher-agent--aggregate-a2a-results task-id err-payload results total original-payloads final-callback parent-buf))
     (wake-cb
      (when (and child-buf (buffer-live-p child-buf))
        (macher-agent-pop-wake-callback (buffer-name child-buf)))
      (setq state (plist-put state :wake-cb wake-cb))
      (setq state (plist-put state :wake-msg instructions))
      (setq state (plist-put state :wake-sender sender-name)))
     ((and (eq transit-type :peer-to-peer)
           child-buf
           (buffer-live-p child-buf))
      (with-current-buffer child-buf
        (setq-local macher-agent-message-queue
                    (append macher-agent-message-queue (list (or instructions ""))))
        (setq-local macher-agent-message-senders
                    (append macher-agent-message-senders (list sender-name)))
        (when-let* ((ctx (bound-and-true-p macher-agent-persistent-context))
                    ((macher-agent-context-p ctx)))
          (setf (macher-agent-session-message-queue (macher-agent-context-session ctx))
                macher-agent-message-queue)))
      (setq state (plist-put state :queued-peer-msg t)))
     ((and child-buf (buffer-live-p child-buf))
      (with-current-buffer child-buf
        (save-restriction
          (widen)
          (goto-char (point-max))
          (unless (or (bobp)
                      (looking-back "\n\n" (max (point-min) (- (point) 2))))
            (insert (propertize (if (bolp) "\n" "\n\n") 'gptel nil 'front-sticky nil)))
          (insert (propertize (or instructions "") 'gptel nil 'front-sticky nil)
                  (propertize "\n\n" 'gptel nil 'front-sticky nil))))))
    state))

(defun macher-agent-a2a-pipe--bind-closure (state)
  "Bind remote procedure closure in STATE and manage result aggregation."
  (if (or (plist-get state :error-payload)
          (plist-get state :wake-cb)
          (plist-get state :queued-peer-msg))
      state
    (let* ((msg (plist-get state :a2a-msg))
           (raw-task-id (or (when (macher-agent-transit-payload-p msg)
                              (macher-agent-transit-payload-task-id msg))
                            (when (listp msg) (plist-get msg :task-id))
                            (bound-and-true-p macher-agent-current-task-id)
                            (macher-agent-generate-uuid)))
           (task-id (macher-agent--resolve-unique-task-id raw-task-id))
           (shared (plist-get state :shared-state))
           (parent-buf (macher-agent-a2a--extract-parent-buffer shared))
           (parent-name (or (plist-get state :originator-name)
                            (when (and parent-buf (buffer-live-p parent-buf))
                              (buffer-name parent-buf))))
           (meta (if (macher-agent-transit-payload-p msg)
                     (macher-agent-transit-payload-metadata msg)
                   (plist-get msg :metadata)))
           (suppress-patch (if (and meta (plist-member meta :suppress-patch))
                               (plist-get meta :suppress-patch)
                             t))
           (is-bg (when meta (plist-get meta :background)))
           (child-buf (plist-get state :child-buf))
           (results (plist-get shared :results))
           (total (or (plist-get shared :total) 1))
           (final-callback (plist-get shared :final-callback))
           (original-payloads (plist-get shared :original-payloads)))
      (when (and (macher-agent-transit-payload-p msg)
                 (not (equal task-id (macher-agent-transit-payload-task-id msg))))
        (setf (macher-agent-transit-payload-task-id msg) task-id)
        (setq state (plist-put state :a2a-msg msg)))
      (when (and child-buf (buffer-live-p child-buf))
        (with-current-buffer child-buf
          (let* ((called nil)
                 (a2a-cb
                  (lambda (artifact-payload)
                    (unless called
                      (setq called t)
                      (macher-agent-pop-task-callback task-id)
                      (let* ((p (when (macher-agent-transit-payload-p artifact-payload) artifact-payload))
                             (msg-body (if (and p (eq (macher-agent-transit-payload-type p) 'ARTIFACT_UPDATE))
                                           (macher-agent-transit-payload-payload p)
                                         artifact-payload))
                             (actual-task-id (or (when p (macher-agent-transit-payload-task-id p)) task-id)))
                        (when (and (macher-agent-plist-p msg-body) (not (plist-get msg-body :shared-state)))
                          (setq msg-body (plist-put (copy-sequence msg-body) :shared-state shared)))
                        (when (and parent-buf (buffer-live-p parent-buf))
                          (with-current-buffer parent-buf
                            (let ((parent-ctx (macher-agent-resolve-context parent-buf)))
                              (when parent-ctx
                                (setq-local macher-agent-persistent-context parent-ctx)
                                (if p
                                    (setf (macher-agent-transit-payload-target-context p) parent-ctx)
                                  (when (macher-agent-plist-p artifact-payload)
                                    (setq artifact-payload (plist-put (copy-sequence artifact-payload) :target-context parent-ctx))))))
                            (when (fboundp 'macher-agent-run-pipeline)
                              (setq artifact-payload (macher-agent-run-pipeline 'payload-merge artifact-payload)))
                            (when-let* ((merged-ctx (macher-agent-resolve-context artifact-payload)))
                              (setq-local macher-agent-persistent-context merged-ctx))))
                        (macher-agent--aggregate-a2a-results actual-task-id msg-body results total original-payloads final-callback parent-buf))))))
            (macher-agent-register-task-callback task-id a2a-cb)
            (unless is-bg
              (macher-agent-push-routing task-id parent-name suppress-patch))
            (setq state (plist-put state :a2a-cb a2a-cb)))))
      state)))

(defun macher-agent-a2a-pipe--transmit (state)
  "Trigger network transmission or deferred wake closures for STATE."
  (unless (or (plist-get state :error-payload)
              (plist-get state :queued-peer-msg))
    (if-let* ((wake-cb (plist-get state :wake-cb)))
        (when (functionp wake-cb)
          (let ((child-buf (plist-get state :child-buf))
                (wake-msg (plist-get state :wake-msg))
                (wake-sender (plist-get state :wake-sender)))
            ;; Non-recursive deferred peer wake (`TurnLifecycle.tla' DeliverPeer)
            (run-at-time
             0 nil
             (lambda ()
               (let ((invoke
                      (lambda ()
                        (condition-case nil
                            (funcall wake-cb wake-msg nil wake-sender)
                          (wrong-number-of-arguments
                           (funcall wake-cb wake-msg))))))
                 (if (and child-buf (buffer-live-p child-buf))
                     (with-current-buffer child-buf
                       (funcall invoke))
                   (funcall invoke)))))))
      (when-let* ((child-buf (plist-get state :child-buf)))
        (when (buffer-live-p child-buf)
          (with-current-buffer child-buf
            (setq-local macher-agent-active-fsm nil)
            (setq-local macher-agent-staged-submission nil)
            (setq-local macher-agent-submit-recovery-pending nil)
            (setq-local macher-agent-turn-submission-delivered nil)
            (macher-agent-unit-set-state child-buf 'running)
            (let* ((msg (plist-get state :a2a-msg))
                   (task-id (or (macher-agent-transit-payload-task-id msg)
                                (bound-and-true-p macher-agent-current-task-id)))
                   (a2a-cb (or (and task-id (macher-agent-get-task-callback task-id))
                               (plist-get state :a2a-cb)))
                   (target-name (buffer-name child-buf))
                   (callbacks
                    (list :on-success
                          (lambda (res)
                            (let ((cb (and task-id (macher-agent-pop-task-callback task-id)))
                                  (child-ctx (and (buffer-live-p child-buf)
                                                  (buffer-local-value 'macher-agent-persistent-context child-buf))))
                              (when (and cb (functionp cb))
                                (funcall cb (list :status 'success
                                                  :data res
                                                  :task-id task-id
                                                  :buffer-name target-name
                                                  :child-context child-ctx)))))
                          :on-error
                          (lambda (err)
                            (let ((cb (or (and task-id (macher-agent-pop-task-callback task-id)) a2a-cb)))
                              (when (and cb (functionp cb))
                                (funcall cb (list :status 'error
                                                  :error err
                                                  :task-id task-id
                                                  :buffer-name target-name))))))))
              (let ((ctx (make-macher-agent-task-context
                          :target-buffer (current-buffer)
                          :task-id task-id)))
                (macher-agent-gptel-transmit ctx callbacks))))))))
  state)

;;; Unified Unit Lifecycle, Async Push, Settlement, and Reaping (`TurnLifecycle.tla')

(defvar macher-agent--in-settle-fail nil
  "Dynamic list of buffers currently executing `macher-agent-unit-settle-fail'.")

(defvar-local macher-agent--park-abort-cleanup nil
  "Cancel-scope cleanup thunk registered while this buffer is `parked'.")
(put 'macher-agent--park-abort-cleanup 'permanent-local t)

(defun macher-agent-unit--cancel-timer-slot (timer)
  "Cancel TIMER if active and always return nil."
  (when (timerp timer)
    (cancel-timer timer))
  nil)

(defun macher-agent-unit--clear-park-cleanup (buf)
  "Unregister any parked-state abort cleanup on BUF's root cancel scope."
  (when (and (bufferp buf) (buffer-live-p buf))
    (with-current-buffer buf
      (when-let* ((fn macher-agent--park-abort-cleanup))
        (setq-local macher-agent--park-abort-cleanup nil)
        (when-let* ((scope macher-agent-unit-cancel-scope))
          (macher-agent-cancel-scope-unregister scope fn))))))

(defun macher-agent-unit--register-park-cleanup (buf)
  "Register a parked-state abort cleanup on BUF's root cancel scope."
  (when (and (bufferp buf) (buffer-live-p buf))
    (with-current-buffer buf
      (unless macher-agent--park-abort-cleanup
        (let* ((scope (macher-agent-cancel-scope-ensure buf))
               (fn (lambda ()
                     (when (buffer-live-p buf)
                       (with-current-buffer buf
                         (setq-local macher-agent--park-abort-cleanup nil)
                         (when (eq (macher-agent-unit-state-of buf) 'parked)
                           (macher-agent-unit-settle-fail buf nil "Aborted while parked.")))))))
          (setq-local macher-agent--park-abort-cleanup fn)
          (macher-agent-cancel-scope-register scope fn))))))

(defun macher-agent-unit--format-push-items (items)
  "Format list of queued push ITEMS into a wire-only continuation prompt."
  (let ((blocks
         (mapcar
          (lambda (item)
            (if (eq (plist-get item :kind) :trigger)
                (format "[SCHEDULED TRIGGER: %s]\n%s"
                        (or (plist-get item :label) "Reminder")
                        (or (plist-get item :result) ""))
              (format "[ASYNC RESULT: %s]\n%s"
                      (or (plist-get item :label) "Background operation")
                      (or (plist-get item :result) ""))))
          items)))
    (concat
     (if (cl-every (lambda (it) (eq (plist-get it :kind) :trigger)) items)
         "[SYSTEM SCHEDULED TRIGGER] A scheduled one-shot trigger fired. Review the reminder below and continue your task.\n\n"
       "[SYSTEM ASYNC COMPLETION] Background operation(s) finished. Review the results below and continue your task.\n\n")
     (string-join blocks "\n\n"))))

(defun macher-agent-unit--fire-push-wake (buf)
  "Send queued wire-only async push results for parked BUF."
  (when (and (bufferp buf) (buffer-live-p buf))
    (let ((u (macher-agent-unit-ensure buf)))
      (setf (macher-agent-unit-push-timer u) nil)
      (when (and (macher-agent-unit-pending-push u)
                 (memq (macher-agent-unit-state u) '(parked idle))
                 (not (macher-agent--live-fsm-for-buffer buf)))
        (let* ((items (macher-agent-unit-pending-push u))
               (prompt-text (macher-agent-unit--format-push-items items)))
          (setf (macher-agent-unit-in-flight-push u)
                (append (macher-agent-unit-in-flight-push u) items))
          (setf (macher-agent-unit-pending-push u) nil)
          (macher-agent-unit--clear-park-cleanup buf)
          (macher-agent-unit-set-state buf 'running)
          (condition-case err
              (if (functionp macher-agent-send-push-turn-function)
                  (funcall macher-agent-send-push-turn-function buf prompt-text)
                (macher-agent-trigger-buffer
                 buf prompt-text :auto-send t :defer-send nil :allow-idle-subagent t))
            (error
             (message "Macher-Agent push wake error in %s: %s"
                      (buffer-name buf) (error-message-string err))
             (setf (macher-agent-unit-pending-push u)
                   (append (macher-agent-unit-in-flight-push u)
                           (macher-agent-unit-pending-push u)))
             (setf (macher-agent-unit-in-flight-push u) nil)
             (macher-agent-unit-set-state buf 'parked)
             (macher-agent-unit--register-park-cleanup buf))))))))

(defun macher-agent-unit--schedule-push-wake (buf)
  "Arm a 0-second deferred push wake timer on BUF when not already armed."
  (when (and (bufferp buf) (buffer-live-p buf))
    (let ((u (macher-agent-unit-ensure buf)))
      (or (and (timerp (macher-agent-unit-push-timer u))
               (macher-agent-unit-push-timer u))
          (setf (macher-agent-unit-push-timer u)
                (run-at-time 0 nil #'macher-agent-unit--fire-push-wake buf))))))

(defun macher-agent-unit-enqueue-push (buf label result &optional kind inline-skills)
  "Queue completed async RESULT for LABEL (of KIND) onto BUF.
Optional INLINE-SKILLS captures the inline `@skill' symbols active when
the triggering async operation was launched so push continuations
preserve the same presets and tools.
Schedules a deferred 0-second wire-only continuation wake when BUF is
parked; otherwise holds RESULT until the current turn ends or is folded
as a wire-only suffix on the user's next `gptel-send'."
  (when (and (bufferp buf) (buffer-live-p buf))
    (let ((u (macher-agent-unit-ensure buf)))
      (when (and (eq kind :trigger)
                 (eq (macher-agent-unit-lifecycle u) 'session)
                 (eq (macher-agent-unit-state u) 'failed))
        (macher-agent-unit-set-state buf 'idle))
      (unless (memq (macher-agent-unit-state u) '(disposed failed))
        (let* ((res-str (cond
                         ((stringp result) result)
                         ((listp result)
                          (string-join (mapcar (lambda (x) (format "%s" x)) result) "\n\n"))
                         (t (format "%s" result))))
               (item (list :label (or label "Background operation")
                           :kind (or kind :cli)
                           :result res-str
                           :inline-skills (copy-sequence inline-skills))))
          (setf (macher-agent-unit-pending-push u)
                (append (macher-agent-unit-pending-push u) (list item)))
          (when (and (memq (macher-agent-unit-state u) '(parked idle))
                     (not (macher-agent--live-fsm-for-buffer buf)))
            (macher-agent-unit--schedule-push-wake buf))
          item)))))

(defun macher-agent-unit-consume-push-suffix (buf _fsm)
  "Drain queued push items on BUF as a wire-only prompt suffix for user sends.
Moves `pending-push' to `in-flight-push' and cancels any pending push timer."
  (when (and (bufferp buf) (buffer-live-p buf))
    (let ((u (macher-agent-unit-ensure buf)))
      (when-let* ((items (macher-agent-unit-pending-push u)))
        (setf (macher-agent-unit-push-timer u)
              (macher-agent-unit--cancel-timer-slot (macher-agent-unit-push-timer u)))
        (setf (macher-agent-unit-in-flight-push u)
              (append (macher-agent-unit-in-flight-push u) items))
        (setf (macher-agent-unit-pending-push u) nil)
        (macher-agent-unit--clear-park-cleanup buf)
        (macher-agent-unit--format-push-items items)))))

(defun macher-agent-unit--arm-reap-timer (buf)
  "Arm a 0-second `kill-buffer' timer on already-disposed live BUF.
Maintains `ReapTimerOnlyOnDisposed' from `TurnLifecycle.tla'."
  (when (and (bufferp buf) (buffer-live-p buf)
             (macher-agent-unit-disposed-p buf))
    (let ((u (macher-agent-unit-ensure buf)))
      (setf (macher-agent-unit-reap-timer u)
            (macher-agent-unit--cancel-timer-slot (macher-agent-unit-reap-timer u)))
      (setf (macher-agent-unit-reap-timer u)
            (run-at-time 0 nil
                         (lambda ()
                           (when (buffer-live-p buf)
                             (macher-agent-reap-buffer buf))))))))

(defun macher-agent-unit--dispose-buffer (buf &optional is-kill)
  "Synchronously dispose BUF's logical unit state and arm 0s reap timer.
When IS-KILL is non-nil, skips arming the reap timer because BUF is
already being killed."
  (when (and (bufferp buf) (buffer-live-p buf))
    (let* ((u (macher-agent-unit-ensure buf))
           (already-disposed (eq (macher-agent-unit-state u) 'disposed))
           (buf-name (buffer-name buf))
           (bref (macher-agent-unit-batch-ref u))
           (task-id (buffer-local-value 'macher-agent-current-task-id buf)))
      (setf (macher-agent-unit-batch-ref u) nil)
      (setf (macher-agent-unit-push-timer u)
            (macher-agent-unit--cancel-timer-slot (macher-agent-unit-push-timer u)))
      (setf (macher-agent-unit-wait-timer u)
            (macher-agent-unit--cancel-timer-slot (macher-agent-unit-wait-timer u)))
      (when is-kill
        (setf (macher-agent-unit-reap-timer u)
              (macher-agent-unit--cancel-timer-slot (macher-agent-unit-reap-timer u))))
      (setf (macher-agent-unit-owner u) nil
            (macher-agent-unit-stop-reasons u) nil
            (macher-agent-unit-pending-push u) nil
            (macher-agent-unit-in-flight-push u) nil)
      (with-current-buffer buf
        (setq-local macher-agent-message-queue nil)
        (setq-local macher-agent-message-senders nil))
      (macher-agent-unit--clear-park-cleanup buf)
      (macher-agent-unit-set-state buf 'disposed)
      (unless already-disposed
        (run-hook-with-args 'macher-agent-actor-reap-hook
                            (delete-dups (delq nil (list buf-name task-id)))))
      (macher-agent-remove-active-subagent-registries buf)
      (when bref
        (macher-agent--schedule-batch-deadlock-check bref buf-name))
      (unless is-kill
        (macher-agent-unit--arm-reap-timer buf)))))

(defun macher-agent-reap-buffer (buf)
  "Kill live BUF when its unit has been synchronously disposed."
  (cl-check-type buf buffer)
  (when (and (buffer-live-p buf)
             (macher-agent-unit-disposed-p buf))
    (let ((u (macher-agent-unit-ensure buf)))
      (setf (macher-agent-unit-reap-timer u)
            (macher-agent-unit--cancel-timer-slot (macher-agent-unit-reap-timer u))))
    (macher-agent-remove-active-subagent-registries buf)
    (with-current-buffer buf
      (set-buffer-modified-p nil)
      (ignore-errors (macher-agent-bridge-abort buf))
      (let ((kill-buffer-query-functions nil))
        (kill-buffer buf)))))

(defun macher-agent-unit--abort-detached (buf)
  "Abort all detached work, timers, and queued pushes owned by BUF."
  (when (and (bufferp buf) (buffer-live-p buf))
    (let ((u (macher-agent-unit-ensure buf)))
      (setf (macher-agent-unit-push-timer u)
            (macher-agent-unit--cancel-timer-slot (macher-agent-unit-push-timer u)))
      (when-let* ((ab (macher-agent-unit-active-batch u))
                  ((macher-agent-plist-p ab)))
        (plist-put ab :deadlock-timer
                   (macher-agent-unit--cancel-timer-slot
                    (plist-get ab :deadlock-timer))))
      (setf (macher-agent-unit-pending-push u) nil
            (macher-agent-unit-in-flight-push u) nil
            (macher-agent-unit-active-batch u) nil
            (macher-agent-unit-detached-clis u) nil)
      (macher-agent-unit--clear-park-cleanup buf)
      (macher-agent-cancel-scope-abort-buffer buf))))

(defun macher-agent--get-ownership-keys (parent-ident)
  "Extract ownership tracking keys for string PARENT-IDENT."
  (cl-check-type parent-ident string)
  (let* ((p-buf (get-buffer parent-ident))
         (keys (list parent-ident)))
    (when-let* ((p-buf)
                ((buffer-live-p p-buf))
                (ctx (macher-agent-resolve-context p-buf))
                (p-ws-root (macher-agent-context-project-root ctx))
                (scoped-key (format "%s::%s" (expand-file-name p-ws-root) parent-ident)))
      (push scoped-key keys))
    (when (and (bound-and-true-p macher-agent-a2a-ownership) (hash-table-p macher-agent-a2a-ownership))
      (let ((suffix (format "::%s" parent-ident)))
        (maphash (lambda (k _v)
                   (when (and (stringp k) (string-suffix-p suffix k))
                     (push k keys)))
                 macher-agent-a2a-ownership)))
    (delete-dups (delq nil keys))))

(defun macher-agent--get-children (parent-keys)
  "Retrieve all child agents associated with PARENT-KEYS."
  (let ((children nil))
    (when (and (bound-and-true-p macher-agent-a2a-ownership) (hash-table-p macher-agent-a2a-ownership))
      (dolist (k parent-keys)
        (when-let* ((v (gethash k macher-agent-a2a-ownership)))
          (when (listp v)
            (setq children (append children v))))))
    (delete-dups children)))

(defun macher-agent--reap-child-if-ready (child-ident &optional force-terminal)
  "Synchronously dispose live CHILD-IDENT buffer when eligible for sweep.
Disposes `task' children that have finished, and `parent-turn' children
when FORCE-TERMINAL is non-nil."
  (cl-check-type child-ident buffer)
  (when (buffer-live-p child-ident)
    (let* ((u (macher-agent-unit-ensure child-ident))
           (lc (macher-agent-unit-lifecycle u))
           (st (macher-agent-unit-state u)))
      (when (or (eq st 'disposed)
                (and (eq lc 'task) (memq st '(idle failed)))
                (and force-terminal (eq lc 'parent-turn)))
        (macher-agent-unit--abort-detached child-ident)
        (macher-agent-unit--dispose-buffer child-ident nil)))))

(defun macher-agent--clean-ownership-registry (parent-keys &optional force-terminal)
  "Remove disposed children from the ownership registry for PARENT-KEYS.
When FORCE-TERMINAL is non-nil, include `parent-turn' children."
  (when (and (bound-and-true-p macher-agent-a2a-ownership) (hash-table-p macher-agent-a2a-ownership))
    (dolist (k parent-keys)
      (when-let* ((current-list (gethash k macher-agent-a2a-ownership))
                  ((listp current-list)))
        (let ((remaining
               (cl-remove-if-not
                (lambda (entry)
                  (when-let* ((c-buf (if (bufferp entry) entry (get-buffer entry)))
                              ((buffer-live-p c-buf)))
                    (macher-agent--reap-child-if-ready c-buf force-terminal)
                    (not (macher-agent-unit-disposed-p c-buf))))
                current-list)))
          (if remaining
              (puthash k remaining macher-agent-a2a-ownership)
            (remhash k macher-agent-a2a-ownership)))))))

(defun macher-agent-sweep-subagents (originator-name &optional force-terminal)
  "Execute sweep exclusively for string ORIGINATOR-NAME and FORCE-TERMINAL."
  (cl-check-type originator-name string)
  (let ((visited (make-hash-table :test 'equal)))
    (letrec ((sweep-subagent-tree
              (lambda (parent-ident)
                (let* ((parent-keys (macher-agent--get-ownership-keys parent-ident))
                       (children (macher-agent--get-children parent-keys)))
                  (dolist (child children)
                    (let ((child-buf (if (bufferp child) child (get-buffer child))))
                      (when (and child-buf (buffer-live-p child-buf))
                        (let ((child-name (buffer-name child-buf)))
                          (when (and child-name (not (gethash child-name visited)))
                            (puthash child-name t visited)
                            (funcall sweep-subagent-tree child-name)
                            (macher-agent--reap-child-if-ready child-buf force-terminal))))))
                  (macher-agent--clean-ownership-registry parent-keys force-terminal)))))
      (funcall sweep-subagent-tree originator-name))))

(defun macher-agent-unit-settle-done (buf)
  "Synchronously settle BUF on normal turn completion (`TurnLifecycle.tla')."
  (when (and (bufferp buf) (buffer-live-p buf))
    (with-current-buffer buf
      (let* ((u (macher-agent-unit-ensure buf))
             (buf-name (buffer-name buf))
             (bref (macher-agent-unit-batch-ref u)))
        (setf (macher-agent-unit-batch-ref u) nil)
        (setf (macher-agent-unit-push-timer u)
              (macher-agent-unit--cancel-timer-slot (macher-agent-unit-push-timer u)))
        (setf (macher-agent-unit-wait-timer u)
              (macher-agent-unit--cancel-timer-slot (macher-agent-unit-wait-timer u)))
        (setf (macher-agent-unit-stop-reasons u) nil
              (macher-agent-unit-pending-push u) nil
              (macher-agent-unit-in-flight-push u) nil)
        (macher-agent-unit--clear-park-cleanup buf)
        ;; Explicit completion (e.g. submit_task_result) cancels abandoned detached work
        (when (macher-agent-unit-has-detached-work-p u)
          (macher-agent-unit--abort-detached buf))
        (macher-agent-sweep-subagents buf-name t)
        (if (eq (macher-agent-unit-lifecycle u) 'task)
            (macher-agent-unit--dispose-buffer buf nil)
          (macher-agent-unit-set-state buf 'idle))
        (when bref
          (macher-agent--schedule-batch-deadlock-check bref buf-name))))))

(defun macher-agent-unit-settle-fail (buf &optional is-kill err-msg force-dispose)
  "Synchronously settle BUF on abort, error, premature halt, or buffer kill.
When IS-KILL is non-nil, BUF is already being killed so no reap timer is
armed.  ERR-MSG is delivered to any waiting parent callers.  When
FORCE-DISPOSE is non-nil, dispose BUF synchronously even if its lifecycle
is `parent-turn'.  Cascades cleanup to owned descendants
\(`TurnLifecycle.tla' SettleFail)."
  (when (and (bufferp buf) (buffer-live-p buf)
             (not (memq buf macher-agent--in-settle-fail)))
    (let ((macher-agent--in-settle-fail (cons buf macher-agent--in-settle-fail)))
      (with-current-buffer buf
        (let* ((u (macher-agent-unit-ensure buf))
               (buf-name (buffer-name buf))
               (bref (macher-agent-unit-batch-ref u))
               (lc (macher-agent-unit-lifecycle u))
               (was-parked (eq (macher-agent-unit-state u) 'parked))
               (was-disposed (eq (macher-agent-unit-state u) 'disposed)))
          (setf (macher-agent-unit-batch-ref u) nil)
          (setf (macher-agent-unit-push-timer u)
                (macher-agent-unit--cancel-timer-slot (macher-agent-unit-push-timer u)))
          (setf (macher-agent-unit-wait-timer u)
                (macher-agent-unit--cancel-timer-slot (macher-agent-unit-wait-timer u)))
          (when is-kill
            (setf (macher-agent-unit-reap-timer u)
                  (macher-agent-unit--cancel-timer-slot (macher-agent-unit-reap-timer u))))
          (setf (macher-agent-unit-stop-reasons u) nil
                (macher-agent-unit-pending-push u) nil
                (macher-agent-unit-in-flight-push u) nil)
          (setq-local macher-agent-staged-submission nil)
          (setq-local macher-agent-submit-recovery-pending nil)
          (setq-local macher-agent-turn-submission-delivered nil)
          (macher-agent-unit--clear-park-cleanup buf)
          ;; Abort active FSM and cancel scope (kills detached CLIs and active batch)
          (when-let* ((af (bound-and-true-p macher-agent-active-fsm)))
            (setq-local macher-agent-active-fsm nil)
            (unless (memq (and (fboundp 'gptel-fsm-state)
                               (ignore-errors (gptel-fsm-state af)))
                          '(DONE ERRS ABRT))
              (ignore-errors (macher-agent-bridge-abort buf))))
          (macher-agent-unit--abort-detached buf)
          ;; Cascade to owned children (`Descendants(a)' in `TurnLifecycle.tla')
          (let* ((parent-keys (macher-agent--get-ownership-keys buf-name))
                 (children (macher-agent--get-children parent-keys)))
            (dolist (child children)
              (let ((c-buf (if (bufferp child) child (get-buffer child))))
                (when (and c-buf (buffer-live-p c-buf) (not (eq c-buf buf)))
                  (let* ((cu (macher-agent-unit-ensure c-buf))
                         (clc (macher-agent-unit-lifecycle cu)))
                    (if (eq clc 'session)
                        ;; Abort running work delegated by this parent without killing session buffer
                        (when (memq (macher-agent-unit-state cu)
                                    '(running sync-batch sync-cli parked waiting-msg deactivating))
                          (macher-agent-unit-settle-fail c-buf nil "Parent aborted or killed." nil))
                      (macher-agent-unit-settle-fail c-buf nil "Parent aborted or killed." t))))))
            (dolist (k parent-keys)
              (remhash k macher-agent-a2a-ownership)))
          ;; Clear wake callback and drain any pending routing frames with error
          (macher-agent-pop-wake-callback buf-name)
          (macher-agent--drain-routing-on-halt err-msg)
          (let* ((owner (macher-agent-unit-owner u))
                 (owner-dead (and owner (or (not (buffer-live-p owner))
                                            (macher-agent-unit-disposed-p owner))))
                 (dispose-self (or is-kill was-disposed force-dispose
                                   (eq lc 'task)
                                   (and (eq lc 'parent-turn) owner-dead))))
            (if dispose-self
                (macher-agent-unit--dispose-buffer buf is-kill)
              (macher-agent-unit-set-state buf 'failed)
              (when (and was-parked (not is-kill)
                         (bound-and-true-p gptel-mode)
                         (fboundp 'gptel--update-status))
                (gptel--update-status " Aborted" 'error))))
          (when bref
            (macher-agent--schedule-batch-deadlock-check bref buf-name)))))))

(defun macher-agent-deliver-staged-submission (buf &optional keep-fsm)
  "Deliver any staged `submit_task_result' payload queued on BUF.
Updates unit state and cancels abandoned detached work BEFORE invoking
parent completion callbacks so synchronous re-delegation succeeds.
When KEEP-FSM is non-nil, leave `macher-agent-active-fsm' untouched."
  (when (and (bufferp buf) (buffer-live-p buf))
    (with-current-buffer buf
      (when-let* ((staged (bound-and-true-p macher-agent-staged-submission)))
        (setq-local macher-agent-staged-submission nil)
        (setq-local macher-agent-submit-recovery-pending nil)
        (unless keep-fsm
          (setq-local macher-agent-active-fsm nil))
        (let* ((u (macher-agent-unit-ensure buf))
               (a2a-payload (plist-get staged :a2a-payload))
               (delivered-id (or (plist-get staged :task-id)
                                 (when (and a2a-payload
                                            (macher-agent-transit-payload-p a2a-payload))
                                   (macher-agent-transit-payload-task-id a2a-payload))))
               (valid-ctx (plist-get staged :context))
               (suppress (plist-get staged :suppress)))
          (setq-local macher-agent-turn-submission-delivered
                      (if delivered-id (list :task-id delivered-id) t))
          (setf (macher-agent-unit-stop-reasons u) nil)
          (when (fboundp 'macher-agent-pop-routing)
            (macher-agent-pop-routing))
          ;; Cancel any abandoned detached work on explicit submission
          (when (macher-agent-unit-has-detached-work-p u)
            (macher-agent-unit--abort-detached buf))
          (let ((exited-bref nil)
                (exited-name (buffer-name buf)))
            (if (bound-and-true-p macher-agent-routing-stack)
                (macher-agent-unit-set-state buf 'idle)
              (setq exited-bref (macher-agent-unit-batch-ref u))
              (setf (macher-agent-unit-batch-ref u) nil)
              (when suppress
                (setq-local macher-agent-suppress-patch t))
              (if (eq (macher-agent-unit-lifecycle u) 'task)
                  (macher-agent-unit--dispose-buffer buf nil)
                (macher-agent-unit-set-state buf 'idle)))
            (when (and (not keep-fsm)
                       (bound-and-true-p gptel-mode)
                       (fboundp 'gptel--update-status))
              (gptel--update-status " Ready" 'success))
            (when a2a-payload
              (macher-agent-a2a-dispatch (list a2a-payload) nil valid-ctx))
            (when exited-bref
              (macher-agent--schedule-batch-deadlock-check exited-bref exited-name)))
          t)))))

(defun macher-agent-submit-direct-task-result (buf final-answer &optional task-id context)
  "Stage and deliver FINAL-ANSWER directly for toolless sub-agent BUF.
Uses optional TASK-ID and CONTEXT."
  (when (and (bufferp buf) (buffer-live-p buf))
    (with-current-buffer buf
      (let* ((ctx (or (macher-agent-resolve-context buf)
                      (macher-agent-resolve-context context)))
             (route-frame (car-safe (bound-and-true-p macher-agent-routing-stack)))
             (target-name (plist-get route-frame :originator-name))
             (callback-id (or (plist-get route-frame :task-id)
                              (bound-and-true-p macher-agent-current-task-id)
                              task-id))
             (suppress (plist-get route-frame :suppress-patch))
             (meta (list :suppress-patch suppress
                         :ephemeral (eq (macher-agent-unit-lifecycle-of buf) 'task))))
        (when callback-id
          (setq-local macher-agent-current-task-id callback-id)
          (setq-local macher-agent-task-result final-answer)
          (when (and suppress (macher-agent-valid-context-p ctx))
            (setf (macher-agent-context-plugins ctx)
                  (plist-put (copy-sequence (macher-agent-context-plugins ctx))
                             :suppress-patch t)))
          (let* ((valid-ctx (when (macher-agent-valid-context-p ctx) ctx))
                 (raw-msg (list :payload final-answer
                                :child-context valid-ctx
                                :metadata meta))
                 (msg-payload (macher-agent-run-pipeline 'artifact-compose raw-msg))
                 (a2a-payload (macher-agent-make-a2a-payload
                               :transit-type :subagent-to-parent
                               :type 'ARTIFACT_UPDATE
                               :task-id callback-id
                               :target-buffer target-name
                               :target-context valid-ctx
                               :parent-context valid-ctx
                               :child-context valid-ctx
                               :shared-state (list :task-id callback-id)
                               :payload msg-payload
                               :metadata meta)))
            (setq-local macher-agent-staged-submission
                        (list :a2a-payload a2a-payload
                              :context valid-ctx
                              :suppress suppress
                              :task-id callback-id))
            (macher-agent-deliver-staged-submission buf t)))))))

(setq macher-agent-direct-task-submit-function #'macher-agent-submit-direct-task-result)

(defun macher-agent--drain-routing-on-halt (&optional err-msg)
  "Pop remaining routing frames and notify waiting callbacks with ERR-MSG."
  (let ((msg (or err-msg "Sub-agent halted before submitting task result.")))
    (while (or (bound-and-true-p macher-agent-routing-stack)
               (bound-and-true-p macher-agent-current-task-id))
      (let* ((frame (when (bound-and-true-p macher-agent-routing-stack)
                      (macher-agent-pop-routing)))
             (task-id (or (plist-get frame :task-id)
                          (bound-and-true-p macher-agent-current-task-id))))
        (setq-local macher-agent-current-task-id nil)
        (when task-id
          (when-let* ((cb (macher-agent-pop-task-callback task-id)))
            (funcall cb (list :status 'error
                              :error msg
                              :task-id task-id))))))))

(defun macher-agent-unit-on-turn-end (buf &optional fsm-state)
  "Unified turn-settlement handler for BUF given terminal FSM-STATE.
Implements `DONE' (submit, park, or settle), `ERRS' (Root push restore
and parked retention vs sub-agent fail), and `ABRT' from `TurnLifecycle.tla'."
  (when (and (bufferp buf) (buffer-live-p buf))
    (with-current-buffer buf
      (let* ((u (macher-agent-unit-ensure buf))
             (state (or fsm-state 'DONE))
             (has-active-task (or (bound-and-true-p macher-agent-routing-stack)
                                  (bound-and-true-p macher-agent-current-task-id))))
        (cond
         ((eq state 'ABRT)
          (macher-agent-unit-settle-fail buf nil "Aborted."))
         ((eq state 'ERRS)
          (setf (macher-agent-unit-stop-reasons u) nil)
          ;; Restore in-flight push back to pending-push so provider errors never drop async results
          (when (macher-agent-unit-in-flight-push u)
            (setf (macher-agent-unit-pending-push u)
                  (append (macher-agent-unit-in-flight-push u)
                          (macher-agent-unit-pending-push u)))
            (setf (macher-agent-unit-in-flight-push u) nil))
          (if (and (not has-active-task)
                   (eq (macher-agent-unit-lifecycle u) 'session)
                   (macher-agent-unit-has-async-pending-p u))
              (progn
                (macher-agent-unit-set-state buf 'parked)
                (macher-agent-unit--register-park-cleanup buf)
                (macher-agent-update-parked-header-status buf))
            (macher-agent-unit-settle-fail buf nil "Provider error.")))
         (t
          (setf (macher-agent-unit-stop-reasons u) nil
                (macher-agent-unit-in-flight-push u) nil)
          (let ((delivered (or (macher-agent-deliver-staged-submission buf)
                               (bound-and-true-p macher-agent-turn-submission-delivered))))
            (setq-local macher-agent-turn-submission-delivered nil)
            (cond
             ((bound-and-true-p macher-agent-submit-recovery-pending)
              nil)
             (delivered
              (unless (bound-and-true-p macher-agent-routing-stack)
                (if (macher-agent-unit-disposed-p buf)
                    (macher-agent-sweep-subagents (buffer-name buf) t)
                  (macher-agent-unit-settle-done buf))))
             ((macher-agent-unit-has-async-pending-p u)
              (macher-agent-unit-set-state buf 'parked)
              (macher-agent-unit--register-park-cleanup buf)
              (macher-agent-update-parked-header-status buf)
              (when (macher-agent-unit-pending-push u)
                (macher-agent-unit--schedule-push-wake buf)))
             ((or (bound-and-true-p macher-agent-routing-stack)
                  (bound-and-true-p macher-agent-current-task-id))
              (macher-agent-unit-settle-fail
               buf nil "Sub-agent halted before submitting task result."))
             (t
              (macher-agent-unit-settle-done buf))))))))))

(defun macher-agent-unit-post-response (_beg _end)
  "Fallback turn settlement on `gptel-post-response-functions' without FSM flush."
  (let* ((af (bound-and-true-p macher-agent-active-fsm))
         (has-flush-handler
          (and af
               (fboundp 'gptel-fsm-handlers)
               (memq #'macher-agent-gptel-trigger-flush
                     (alist-get 'DONE (ignore-errors (gptel-fsm-handlers af)))))))
    (unless has-flush-handler
      (macher-agent-unit-on-turn-end (current-buffer) 'DONE))))

(defun macher-agent--on-kill-buffer-unit ()
  "Cascade unit disposal and parent failure on `kill-buffer-hook'."
  (when (or (macher-agent-unit-p macher-agent-unit)
            (bound-and-true-p macher-agent-is-workspace)
            (bound-and-true-p macher-agent-routing-stack)
            (bound-and-true-p macher-agent-current-task-id)
            (bound-and-true-p macher-agent-active-fsm))
    (macher-agent-unit-settle-fail (current-buffer) t "Buffer killed.")))

;;; Sub-Agent Buffer Creation Pipeline

(defvar macher-agent-subagent-pipeline-functions
  '(macher-agent-subagent-pipe--normalize-args
    macher-agent-subagent-pipe--resolve-context
    macher-agent-subagent-pipe--init-buffer
    macher-agent-subagent-pipe--register)
  "Store chained reducer pipeline to construct and initialise a subagent buffer.")

(defun macher-agent-subagent-pipe--normalize-args (state)
  "Ensure `:parent-buffer' in STATE defaults to `current-buffer'."
  (if (plist-get state :parent-buffer)
      state
    (plist-put state :parent-buffer (current-buffer))))

(defun macher-agent-subagent-pipe--resolve-context (state)
  "Resolve and clone context in STATE and determine target directory."
  (let* ((parent (plist-get state :parent-buffer))
         (dir (plist-get state :dir))
         (ctx (plist-get state :context))
         (resolved-ctx (or (macher-agent-resolve-context ctx)
                           (macher-agent-resolve-context parent)
                           (macher-agent-resolve-context dir)))
         (cloned-ctx (when resolved-ctx
                       (let ((c (macher-agent-clone-context resolved-ctx)))
                         (when (and (bufferp parent) (buffer-live-p parent))
                           (setf (macher-agent-context-parent-buffer c) parent))
                         c)))
         (target-dir (or dir
                         (when cloned-ctx
                           (macher-agent-context-project-root cloned-ctx))
                         default-directory)))
    (plist-put (plist-put (plist-put state :resolved-ctx resolved-ctx)
                          :cloned-ctx cloned-ctx)
               :target-dir target-dir)))

(defun macher-agent-subagent-pipe--init-buffer (state)
  "Pipeline step 3: Create and initialise subagent buffer in STATE."
  (let* ((name (plist-get state :name))
         (target-dir (plist-get state :target-dir))
         (parent (plist-get state :parent-buffer))
         (cloned-ctx (plist-get state :cloned-ctx))
         (presets (plist-get state :presets))
         (buf (get-buffer-create name)))
    (macher-agent--configure-subagent-buffer buf parent target-dir)
    (with-current-buffer buf
      (when (and (bufferp parent) (buffer-live-p parent))
        (setq-local macher-agent-suppress-patch
                    (with-current-buffer parent (bound-and-true-p macher-agent-suppress-patch)))
        (setq-local macher-agent-boot-directive
                    (with-current-buffer parent (bound-and-true-p macher-agent-boot-directive))))
      (when cloned-ctx
        (setf (macher-agent-context-owner-buffer cloned-ctx) buf)
        (setq-local macher-agent-persistent-context cloned-ctx))
      (macher-agent-unit-set-lifecycle buf 'task parent)
      (macher-agent-unit-set-state buf 'idle)
      (when presets
        (let ((preset-list (if (vectorp presets) (append presets nil) (ensure-list presets))))
          (setq-local macher-agent-presets preset-list)
          (macher-agent-apply-preset preset-list)))
      (macher-agent--install-subagent-hooks))
    (plist-put state :target-buf buf)))

(defun macher-agent-subagent-pipe--register (state)
  "Register subagent from STATE using unified child tracking."
  (let* ((name (plist-get state :name))
         (target-dir (plist-get state :target-dir))
         (cloned-ctx (plist-get state :cloned-ctx))
         (parent-ctx (or (plist-get state :resolved-ctx)
                         (macher-agent-resolve-context (plist-get state :parent-buffer)))))
    (when (and parent-ctx cloned-ctx)
      (macher-agent--register-child-process name target-dir parent-ctx cloned-ctx))
    state))

(defun macher-agent-add-subagent (name &optional presets parent-buf dir context)
  "Create sub-agent buffer NAME.
Applies optional PRESETS, PARENT-BUF, DIR, and CONTEXT."
  (interactive "sSub-agent name: ")
  (let ((initial-state (list :name name
                             :presets presets
                             :parent-buffer parent-buf
                             :dir dir
                             :context context)))
    (plist-get (seq-reduce (lambda (state pipe-fn)
                             (if (functionp pipe-fn)
                                 (funcall pipe-fn state)
                               state))
                           macher-agent-subagent-pipeline-functions
                           initial-state)
               :target-buf)))

(defun macher-agent--register-child-process (name target-dir parent-ctx cloned-ctx)
  "Register child NAME at TARGET-DIR in PARENT-CTX and CLONED-CTX."
  (cl-check-type cloned-ctx macher-agent-context)
  (cl-check-type parent-ctx macher-agent-context)
  (when (boundp 'macher-agent-active-subagents)
    (setq macher-agent-active-subagents
          (cons (cons name target-dir)
                (cl-delete name macher-agent-active-subagents :key (lambda (e) (if (consp e) (car e) e)) :test #'equal))))
  (setf (macher-agent-context-subagents cloned-ctx)
        (cons (cons name target-dir)
              (cl-delete name (macher-agent-context-subagents cloned-ctx) :key (lambda (e) (if (consp e) (car e) e)) :test #'equal)))
  (setf (macher-agent-context-subagents parent-ctx)
        (cons (cons name target-dir)
              (cl-delete name (macher-agent-context-subagents parent-ctx) :key (lambda (e) (if (consp e) (car e) e)) :test #'equal))))

(defun macher-agent-unit--pending-async-labels (unit)
  "Return human-readable summary of pending async operations owned by UNIT."
  (let ((labels nil))
    (when (macher-agent-unit-active-batch unit)
      (push "sub-agent batch" labels))
    (dolist (scope (macher-agent-unit-detached-clis unit))
      (let ((lbl (and (macher-agent-cancel-scope-p scope)
                      (macher-agent-cancel-scope-label scope))))
        (push (if (and (stringp lbl) (not (string-empty-p lbl)))
                  lbl
                "background CLI")
              labels)))
    (dolist (item (macher-agent-unit-pending-push unit))
      (let ((lbl (and (listp item) (plist-get item :label))))
        (push (if (and (stringp lbl) (not (string-empty-p lbl)))
                  (format "%s (queued)" lbl)
                "queued async result")
              labels)))
    (setq labels (delete-dups (nreverse labels)))
    (if labels (string-join labels ", ") "background work")))

(defun macher-agent-submit-task-result (final-answer &optional task-id context)
  "Stage or deliver FINAL-ANSWER for the active sub-agent task.
Resolves target buffer and routing metadata using optional TASK-ID and
CONTEXT.  Signals an error when no active task ID or routing frame exists.
Rejects premature submission with an error string while the caller still
owns live detached CLIs, an active sub-agent batch, or undelivered queued
push results."
  (let* ((explicit-ctx (macher-agent-resolve-context context))
         (caller-fsm (macher-agent-get-active-fsm))
         (target-buf (or (when (and explicit-ctx (fboundp 'macher-agent-context-owner-buffer))
                           (let ((ob (macher-agent-context-owner-buffer explicit-ctx)))
                             (when (and (bufferp ob) (buffer-live-p ob)) ob)))
                         (when caller-fsm
                           (or (ignore-errors (plist-get (gptel-fsm-info caller-fsm) :buffer))
                               (when (fboundp 'gptel-fsm-buffer)
                                 (ignore-errors (funcall (symbol-function 'gptel-fsm-buffer) caller-fsm)))))
                         (current-buffer)))
         (ctx (or (macher-agent-resolve-context target-buf)
                  explicit-ctx
                  (macher-agent-resolve-context (current-buffer)))))
    (unless (and (bufferp target-buf) (buffer-live-p target-buf))
      (error "Target sub-agent buffer is no longer live"))
    (with-current-buffer target-buf
      (let* ((unit (macher-agent-unit-ensure target-buf))
             (route-frame (car-safe (bound-and-true-p macher-agent-routing-stack)))
             (target-name (plist-get route-frame :originator-name))
             (callback-id (or (plist-get route-frame :task-id)
                              (bound-and-true-p macher-agent-current-task-id)
                              task-id))
             (suppress (plist-get route-frame :suppress-patch))
             (meta (list :suppress-patch suppress
                         :ephemeral (eq (macher-agent-unit-lifecycle-of target-buf) 'task))))
        (unless callback-id
          (error "STRICT CONTRACT VIOLATION: Payload missing required task-id"))
        (if (macher-agent-unit-has-async-pending-p unit)
            (format "ERROR: Cannot call submit_task_result while background operation(s) (%s) are still running or queued for delivery. Do NOT submit yet — stop calling tools and reply with one brief plain-text sentence so your turn ends and the full output is pushed automatically when ready."
                    (macher-agent-unit--pending-async-labels unit))
          (setq-local macher-agent-current-task-id callback-id)
          (setq-local macher-agent-task-result final-answer)
          (when (and suppress (macher-agent-valid-context-p ctx))
            (setf (macher-agent-context-plugins ctx)
                  (plist-put (copy-sequence (macher-agent-context-plugins ctx))
                             :suppress-patch t)))
          (let* ((valid-ctx (when (macher-agent-valid-context-p ctx) ctx))
                 (raw-msg (list :payload final-answer
                                :child-context valid-ctx
                                :metadata meta))
                 (msg-payload (macher-agent-run-pipeline 'artifact-compose raw-msg))
                 (a2a-payload (macher-agent-make-a2a-payload
                               :transit-type :subagent-to-parent
                               :type 'ARTIFACT_UPDATE
                               :task-id callback-id
                               :target-buffer target-name
                               :target-context valid-ctx
                               :parent-context valid-ctx
                               :child-context valid-ctx
                               :shared-state (list :task-id callback-id)
                               :payload msg-payload
                               :metadata meta))
                 (buf-fsm (bound-and-true-p macher-agent-active-fsm))
                 (active-tool-fsm
                  (and buf-fsm
                       (fboundp 'gptel-fsm-state)
                       (memq (ignore-errors (gptel-fsm-state buf-fsm)) '(TOOL TPRE))
                       (let ((inf (ignore-errors (gptel-fsm-info buf-fsm))))
                         (eq (plist-get inf :buffer) target-buf)))))
            (setq-local macher-agent-staged-submission
                        (list :a2a-payload a2a-payload
                              :context valid-ctx
                              :suppress suppress
                              :task-id callback-id))
            (if active-tool-fsm
                (progn
                  (macher-agent-turn-request-stop target-buf :submit buf-fsm)
                  "SUCCESS: Result submitted.")
              (macher-agent-deliver-staged-submission target-buf t)
              "SUCCESS: Result submitted. STOP NOW.")))))))

(defun macher-agent--extract-a2a-result-string (item)
  "Format aggregated A2A result ITEM into a plain string."
  (cond
   ((stringp item) item)
   ((and (listp item) (plist-get item :error))
    (format "ERROR: %s" (plist-get item :error)))
   ((and (listp item) (plist-get item :payload))
    (let ((p (plist-get item :payload)))
      (if (and (listp p) (plist-get p :payload))
          (format "%s" (plist-get p :payload))
        (format "%s" p))))
   ((and (listp item) (plist-get item :data))
    (format "%s" (plist-get item :data)))
   (t (format "%s" item))))

(defun macher-agent-delegate-tasks (tasks resolve-fn &optional context as-list)
  "Delegate vector of TASKS to sub-agents with 10s sync-then-async handoff.
Enforces at most one active sub-agent batch per orchestrator buffer.
Calls completing within `macher-agent-async-handoff-timeout' return
inline to RESOLVE-FN; longer batches return `[ASYNC HANDOFF]' and push
their aggregated results via a wire-only continuation turn on completion.
Uses optional CONTEXT; when AS-LIST is non-nil, inline results are passed
as a list of strings."
  (let* ((ctx (or (macher-agent-resolve-context context)
                  (macher-agent-resolve-context (current-buffer))))
         (parent-buf (or (and (macher-agent-valid-context-p ctx)
                              (let ((ob (macher-agent-context-owner-buffer ctx)))
                                (when (and (bufferp ob) (buffer-live-p ob)) ob)))
                         (current-buffer)))
         (unit (macher-agent-unit-ensure parent-buf)))
    (cond
     ((not (vectorp tasks))
      (funcall resolve-fn "ERROR: Tasks parameter must be a vector of task specifications."))
     ((macher-agent-unit-active-batch unit)
      (funcall resolve-fn
               "ERROR: A sub-agent batch is already executing for this agent. Do NOT call delegate-tasks-to-subagents again — stop calling tools and reply with one brief plain-text sentence so your turn ends and the result is pushed automatically when ready."))
     ((cl-some (lambda (it) (eq (plist-get it :kind) :batch))
               (macher-agent-unit-pending-push unit))
      (funcall resolve-fn
               "ERROR: Your previous sub-agent batch has already finished and its result is queued for immediate delivery. Do NOT spawn another batch yet — stop calling tools and reply with one brief plain-text sentence so your turn ends and the completed result is delivered immediately."))
     ((zerop (length tasks))
      (funcall resolve-fn (if as-list nil "")))
     (t
      (let* ((target-names nil)
             (task-ids nil)
             (batch-rec (list :id (macher-agent-generate-uuid)
                              :children nil
                              :task-ids nil
                              :cancelled nil
                              :cleared nil
                              :deadlock-timer nil
                              :exited-peers nil))
             (payloads
              (cl-loop for t-spec across tasks
                       for raw-buf = (plist-get t-spec :buffer_name)
                       for buf-name = (cond ((stringp raw-buf) raw-buf)
                                            ((symbolp raw-buf) (symbol-name raw-buf))
                                            (t (format "%s" raw-buf)))
                       for presets = (or (plist-get t-spec :presets)
                                         (plist-get t-spec :skill))
                       for instructions = (or (plist-get t-spec :instructions)
                                              (plist-get t-spec :prompt))
                       for lifetime = (macher-agent--normalize-lifetime
                                       (plist-get t-spec :lifetime))
                       for task-id = (macher-agent-generate-uuid)
                       do (push buf-name target-names)
                       do (push task-id task-ids)
                       collect
                       (macher-agent-make-a2a-payload
                        :transit-type :root-to-subagent
                        :type 'TASK_DELEGATION
                        :task-id task-id
                        :target-buffer buf-name
                        :target-context ctx
                        :parent-context ctx
                        :child-context ctx
                        :payload (list :instructions instructions)
                        :metadata (append (list :buffer_name buf-name
                                                :presets presets
                                                :ephemeral (not (eq lifetime 'parent-turn))
                                                :suppress-patch t
                                                :batch-ref batch-rec)
                                          (when lifetime (list :lifetime lifetime))))))
             (ordered-names (nreverse target-names))
             (ordered-ids (nreverse task-ids))
             (clear-batch
              (lambda ()
                (plist-put batch-rec :cleared t)
                (plist-put batch-rec :deadlock-timer
                           (macher-agent-unit--cancel-timer-slot
                            (plist-get batch-rec :deadlock-timer)))
                (dolist (cname ordered-names)
                  (when-let* ((cbuf (get-buffer cname))
                              ((buffer-live-p cbuf))
                              (cu (buffer-local-value 'macher-agent-unit cbuf))
                              ((macher-agent-unit-p cu))
                              ((eq (macher-agent-unit-batch-ref cu) batch-rec)))
                    (setf (macher-agent-unit-batch-ref cu) nil)))
                (when (eq (macher-agent-unit-active-batch unit) batch-rec)
                  (setf (macher-agent-unit-active-batch unit) nil))
                (when (and (buffer-live-p parent-buf)
                           (eq (macher-agent-unit-state unit) 'sync-batch))
                  (macher-agent-unit-set-state parent-buf 'running)))))
        (plist-put batch-rec :children ordered-names)
        (plist-put batch-rec :task-ids ordered-ids)
        (setf (macher-agent-unit-active-batch unit) batch-rec)
        (when (eq (macher-agent-unit-state unit) 'running)
          (macher-agent-unit-set-state parent-buf 'sync-batch))
        (macher-agent-async-handoff
         :buffer parent-buf
         :label (format "Sub-agent batch (%s)" (string-join ordered-names ", "))
         :kind :batch
         :timeout macher-agent-async-handoff-timeout
         :callback resolve-fn
         :on-handoff
         (lambda (_work-scope)
           (when (and (buffer-live-p parent-buf)
                      (eq (macher-agent-unit-state unit) 'sync-batch))
             (macher-agent-unit-set-state parent-buf 'running)))
         :start-fn
         (lambda (finish-fn)
           (let ((work-scope macher-agent-active-cancel-scope))
             (when (macher-agent-cancel-scope-p work-scope)
               (macher-agent-cancel-scope-register
                work-scope
                (lambda ()
                  (unless (plist-get batch-rec :cancelled)
                    (setf (plist-get batch-rec :cancelled) t)
                    (funcall clear-batch)
                    (dolist (tid ordered-ids)
                      (macher-agent-pop-task-callback tid))
                    (dolist (cname ordered-names)
                      (when-let* ((cbuf (get-buffer cname))
                                  ((buffer-live-p cbuf)))
                        (macher-agent-unit-settle-fail
                         cbuf nil "Parent delegated batch cancelled."))))))))
           (with-current-buffer parent-buf
             (macher-agent-a2a-dispatch
              payloads
              (lambda (results)
                (funcall clear-batch)
                (let* ((extracted (if (stringp results)
                                      (list results)
                                    (mapcar #'macher-agent--extract-a2a-result-string
                                            (append results nil))))
                       (formatted (if as-list
                                      extracted
                                    (string-join extracted "\n\n"))))
                  (funcall finish-fn formatted)))
              ctx)))))))))

(defun macher-agent-execute-background-subagents (tasks resolve-fn &optional context as-list)
  "Dispatch vector of independent fire-and-forget background TASKS.
Immediately invokes RESOLVE-FN with dispatch confirmation (or validation
errors) without blocking, occupying `active-batch', parking the caller,
or pushing completion turns back to the caller.  Background sub-agents
run with `:background t' (no window focus steal and no mandatory
`submit_task_result' routing frame), survive the caller's normal `DONE',
merge any VFS edits on completion while the caller remains live, and
self-dispose on completion when their lifetime is `task'.
Uses optional CONTEXT; when AS-LIST is non-nil, pass strings as a list."
  (let* ((ctx (or (macher-agent-resolve-context context)
                  (macher-agent-resolve-context (current-buffer))))
         (parent-buf (or (and (macher-agent-valid-context-p ctx)
                              (let ((ob (macher-agent-context-owner-buffer ctx)))
                                (when (and (bufferp ob) (buffer-live-p ob)) ob)))
                         (current-buffer))))
    (cond
     ((not (vectorp tasks))
      (funcall resolve-fn "ERROR: Tasks parameter must be a vector of task specifications."))
     ((zerop (length tasks))
      (funcall resolve-fn (if as-list nil "")))
     (t
      (let* ((dispatched-names nil)
             (resolved nil)
             (payloads
              (cl-loop for t-spec across tasks
                       for raw-buf = (plist-get t-spec :buffer_name)
                       for buf-name = (cond ((stringp raw-buf) raw-buf)
                                            ((symbolp raw-buf) (symbol-name raw-buf))
                                            (t (format "%s" raw-buf)))
                       for presets = (or (plist-get t-spec :presets)
                                         (plist-get t-spec :skill))
                       for instructions = (or (plist-get t-spec :instructions)
                                              (plist-get t-spec :prompt))
                       for lifetime = (macher-agent--normalize-lifetime
                                       (plist-get t-spec :lifetime))
                       for task-id = (macher-agent-generate-uuid)
                       do (push buf-name dispatched-names)
                       collect
                       (macher-agent-make-a2a-payload
                        :transit-type :root-to-subagent
                        :type 'TASK_DELEGATION
                        :task-id task-id
                        :target-buffer buf-name
                        :target-context ctx
                        :parent-context ctx
                        :child-context ctx
                        :payload (list :instructions instructions)
                        :metadata (append (list :buffer_name buf-name
                                                :presets presets
                                                :background t
                                                :ephemeral (not (eq lifetime 'parent-turn))
                                                :suppress-patch t)
                                          (when lifetime (list :lifetime lifetime)))))))
        (setq dispatched-names (nreverse dispatched-names))
        (with-current-buffer parent-buf
          (macher-agent-a2a-dispatch
           payloads
           (lambda (results)
             (let ((extracted (if (stringp results)
                                  (list results)
                                (mapcar #'macher-agent--extract-a2a-result-string
                                        (append results nil)))))
               (if (not resolved)
                   (progn
                     (setq resolved t)
                     (funcall resolve-fn
                              (if as-list
                                  extracted
                                (string-join extracted "\n\n"))))
                 (dolist (msg extracted)
                   (when (and (stringp msg) (string-prefix-p "ERROR:" msg))
                     (message "Macher-Agent background task error: %s" msg))))))
           ctx))
        (unless resolved
          (setq resolved t)
          (let ((launch-msgs
                 (mapcar (lambda (name)
                           (format "SUCCESS: Background sub-agent '%s' dispatched." name))
                         dispatched-names)))
            (funcall resolve-fn
                     (if as-list
                         launch-msgs
                       (string-join launch-msgs "\n"))))))))))

(defcustom macher-agent-wait-message-timeout 120.0
  "Maximum seconds `wait_for_message' suspends before timing out cleanly.
Set to nil or non-positive to disable bounded wait timeout."
  :type '(choice (const :tag "No timeout" nil) number)
  :group 'macher-agent)

(defcustom macher-agent-deadlock-check-delay 0.15
  "Debounce delay in seconds before checking a batch for peer deadlock."
  :type 'number
  :group 'macher-agent)

(defun macher-agent--check-batch-deadlock (batch-rec)
  "Inspect BATCH-REC siblings and wake waiting peers on true deadlock.
A deadlock exists when zero siblings satisfy
`macher-agent--unit-actively-working-p' and at least one live sibling is
in `waiting-msg' with an active wake callback and empty
`macher-agent-message-queue'."
  (when (and (consp batch-rec) (macher-agent-plist-p batch-rec))
    (plist-put batch-rec :deadlock-timer nil)
    (unless (or (plist-get batch-rec :cancelled)
                (plist-get batch-rec :cleared))
      (let ((any-active nil)
            (waiting-peers nil)
            (exited-names nil))
        (dolist (child (plist-get batch-rec :children))
          (let* ((cname (if (bufferp child) (buffer-name child) (format "%s" child)))
                 (cbuf (if (bufferp child) child (get-buffer cname))))
            (cond
             ((macher-agent--unit-actively-working-p cbuf)
              (setq any-active t))
             ((and (bufferp cbuf) (buffer-live-p cbuf)
                   (let ((u (buffer-local-value 'macher-agent-unit cbuf)))
                     (and (macher-agent-unit-p u)
                          (eq (macher-agent-unit-state u) 'waiting-msg)
                          (macher-agent-get-wake-callback (buffer-name cbuf))
                          (null (buffer-local-value 'macher-agent-message-queue cbuf)))))
              (push (cons (buffer-name cbuf) cbuf) waiting-peers))
             ((or (not (and (bufferp cbuf) (buffer-live-p cbuf)))
                  (let ((u (buffer-local-value 'macher-agent-unit cbuf)))
                    (or (not (macher-agent-unit-p u))
                        (memq (macher-agent-unit-state u) '(disposed idle failed)))))
              (unless (member cname exited-names)
                (push cname exited-names))))))
        (setq waiting-peers (nreverse waiting-peers)
              exited-names (nreverse exited-names))
        (dolist (recorded (plist-get batch-rec :exited-peers))
          (unless (or (member recorded exited-names)
                      (assoc recorded waiting-peers))
            (setq exited-names (append exited-names (list recorded)))))
        (when (and (not any-active) waiting-peers)
          (let* ((waiting-names (mapcar #'car waiting-peers))
                 (err-msg
                  (if exited-names
                      (format "ERROR: Peer deadlock detected — no sibling is actively working (exited: %s). Do not wait further; call submit_task_result with your current status or failure details."
                              (string-join exited-names ", "))
                    (format "ERROR: Peer deadlock detected — all remaining peers (%s) are simultaneously waiting for a message with empty queues. Break the deadlock by sending a message or calling submit_task_result."
                            (string-join waiting-names ", ")))))
            (dolist (entry waiting-peers)
              (unless (or (plist-get batch-rec :cancelled)
                          (plist-get batch-rec :cleared))
                (let* ((wname (car entry))
                       (wbuf (cdr entry))
                       (cb (macher-agent-pop-wake-callback wname)))
                  (when (functionp cb)
                    (if (buffer-live-p wbuf)
                        (with-current-buffer wbuf
                          (condition-case nil
                              (funcall cb err-msg t)
                            (wrong-number-of-arguments
                             (funcall cb err-msg))))
                      (condition-case nil
                          (funcall cb err-msg t)
                        (wrong-number-of-arguments
                         (funcall cb err-msg))))))))))))))

(defun macher-agent--schedule-batch-deadlock-check (batch-rec &optional exited-name)
  "Schedule a debounced deadlock check for BATCH-REC.
When optional EXITED-NAME is non-nil, record it on BATCH-REC so the
deadlock diagnostic names exited siblings."
  (when (and (consp batch-rec)
             (macher-agent-plist-p batch-rec)
             (not (plist-get batch-rec :cancelled))
             (not (plist-get batch-rec :cleared)))
    (when (and (stringp exited-name) (not (string-empty-p exited-name)))
      (let ((exited (plist-get batch-rec :exited-peers)))
        (unless (member exited-name exited)
          (plist-put batch-rec :exited-peers (append exited (list exited-name))))))
    (plist-put batch-rec :deadlock-timer
               (macher-agent-unit--cancel-timer-slot
                (plist-get batch-rec :deadlock-timer)))
    (let ((delay (if (and (numberp macher-agent-deadlock-check-delay)
                          (>= macher-agent-deadlock-check-delay 0))
                     macher-agent-deadlock-check-delay
                   0.15)))
      (plist-put batch-rec :deadlock-timer
                 (run-at-time delay nil #'macher-agent--check-batch-deadlock batch-rec)))))

(setq macher-agent-batch-deadlock-check-function
      #'macher-agent--schedule-batch-deadlock-check)

(defun macher-agent--peer-bare-stem (name)
  "Return lowercased NAME stripped of leading/trailing asterisks and spaces."
  (downcase
   (replace-regexp-in-string
    "\\`\\*+\\|\\*+\\'" ""
    (string-trim (or name "")))))

(defun macher-agent--format-peer-message (msg &optional sender-name)
  "Format peer MSG with optional SENDER-NAME attribution."
  (if (and (stringp sender-name) (not (string-empty-p sender-name)))
      (format "SYSTEM: Message received from %s! Waking up.\n\n=== MESSAGE ===\n%s"
              sender-name msg)
    (format "SYSTEM: Message received! Waking up.\n\n=== MESSAGE ===\n%s" msg)))

(defun macher-agent--resolve-peer-target (raw-name &optional sender-buf)
  "Resolve RAW-NAME to a live peer target buffer from optional SENDER-BUF.
Trims surrounding whitespace, quotes, and backticks.  Prefers exact live
buffers (not `disposed' or `deactivating'); when absent and SENDER-BUF
belongs to a live batch, auto-resolves a uniquely matching live batch
sibling by case-insensitive full name, bare `*'-stripped stem, or unique
`-w<N>' wave suffix.  Returns a plist with `:target-buf' and
`:target-name', plus `:live-siblings', `:exited-siblings', and
`:in-batch' on failure."
  (let* ((raw-str (macher-agent-resolve-buffer-name raw-name))
         (cleaned (string-trim raw-str "[ \t\r\n\"'`]+" "[ \t\r\n\"'`]+"))
         (direct-buf (or (get-buffer raw-str)
                         (and (not (string-empty-p cleaned))
                              (get-buffer cleaned))))
         (direct-live (and direct-buf
                           (buffer-live-p direct-buf)
                           (not (memq (let ((du (buffer-local-value 'macher-agent-unit direct-buf)))
                                        (when (macher-agent-unit-p du) (macher-agent-unit-state du)))
                                      '(disposed deactivating))))))
    (if direct-live
        (list :target-buf direct-buf
              :target-name (buffer-name direct-buf)
              :auto-resolved (not (equal raw-str (buffer-name direct-buf))))
      (let* ((u (and (bufferp sender-buf) (buffer-live-p sender-buf)
                     (buffer-local-value 'macher-agent-unit sender-buf)))
             (bref (and (macher-agent-unit-p u)
                        (macher-agent-unit-batch-ref u)))
             (in-batch (and (macher-agent-plist-p bref)
                            (not (plist-get bref :cancelled))
                            (not (plist-get bref :cleared))
                            (consp (plist-get bref :children))))
             (live-siblings nil)
             (exited-siblings nil))
        (when in-batch
          (dolist (child (plist-get bref :children))
            (let* ((cname (if (bufferp child) (buffer-name child) (format "%s" child)))
                   (cbuf (if (bufferp child) child (get-buffer cname))))
              (unless (and (bufferp sender-buf) (eq cbuf sender-buf))
                (if (and (bufferp cbuf) (buffer-live-p cbuf)
                         (let ((cu (buffer-local-value 'macher-agent-unit cbuf)))
                           (not (and (macher-agent-unit-p cu)
                                     (memq (macher-agent-unit-state cu)
                                           '(disposed deactivating idle failed))))))
                    (push (cons (buffer-name cbuf) cbuf) live-siblings)
                  (push cname exited-siblings)))))
          (setq live-siblings (nreverse live-siblings)
                exited-siblings (nreverse exited-siblings))
          (dolist (rec (plist-get bref :exited-peers))
            (unless (or (member rec exited-siblings)
                        (assoc rec live-siblings)
                        (and (bufferp sender-buf) (buffer-live-p sender-buf)
                             (equal rec (buffer-name sender-buf))))
              (setq exited-siblings (append exited-siblings (list rec))))))
        (let* ((query-down (downcase cleaned))
               (query-stem (macher-agent--peer-bare-stem cleaned))
               (matched
                (when (and in-batch live-siblings (not (string-empty-p query-stem)))
                  (or
                   (let ((m (cl-remove-if-not
                             (lambda (e) (string= (downcase (car e)) query-down))
                             live-siblings)))
                     (when (= (length m) 1) (car m)))
                   (let ((m (cl-remove-if-not
                             (lambda (e)
                               (string= (macher-agent--peer-bare-stem (car e)) query-stem))
                             live-siblings)))
                     (when (= (length m) 1) (car m)))
                   (let* ((re (concat "\\`" (regexp-quote query-stem) "-w[0-9]+\\'"))
                          (m (cl-remove-if-not
                              (lambda (e)
                                (string-match-p re (macher-agent--peer-bare-stem (car e))))
                              live-siblings)))
                     (when (= (length m) 1) (car m)))))))
          (if matched
              (list :target-buf (cdr matched)
                    :target-name (car matched)
                    :auto-resolved t)
            (list :target-buf nil
                  :target-name (if (string-empty-p cleaned) raw-str cleaned)
                  :live-siblings (mapcar #'car live-siblings)
                  :exited-siblings exited-siblings
                  :in-batch in-batch)))))))

(defun macher-agent-send-peer-message (buffer-name message &optional context)
  "Dispatch peer-to-peer MESSAGE to live BUFFER-NAME using optional CONTEXT."
  (let* ((ctx (or (when (macher-agent-valid-context-p context) context)
                  (macher-agent-resolve-context (current-buffer))))
         (fsm (macher-agent-get-active-fsm))
         (sender-buf (or (when (and (macher-agent-valid-context-p ctx)
                                    (fboundp 'macher-agent-context-owner-buffer))
                           (let ((ob (macher-agent-context-owner-buffer ctx)))
                             (when (and (bufferp ob) (buffer-live-p ob)) ob)))
                         (when fsm
                           (let ((b (ignore-errors (plist-get (gptel-fsm-info fsm) :buffer))))
                             (when (and (bufferp b) (buffer-live-p b)) b)))
                         (current-buffer)))
         (sender-name (when (and (bufferp sender-buf) (buffer-live-p sender-buf))
                        (buffer-name sender-buf)))
         (resolved (macher-agent--resolve-peer-target buffer-name sender-buf))
         (target-buf (plist-get resolved :target-buf))
         (actual-name (plist-get resolved :target-name)))
    (if (not (and target-buf (buffer-live-p target-buf)))
        (let ((in-batch (plist-get resolved :in-batch))
              (live-sibs (plist-get resolved :live-siblings))
              (exited-sibs (plist-get resolved :exited-siblings)))
          (cond
           ((and in-batch live-sibs)
            (format "ERROR: Buffer '%s' does not exist. Live batch siblings: %s. Use one of those exact buffer names."
                    actual-name
                    (string-join live-sibs ", ")))
           (in-batch
            (format "ERROR: Buffer '%s' does not exist. No live siblings remain in this batch%s. Do not wait further; call submit_task_result."
                    actual-name
                    (if exited-sibs
                        (format " (exited: %s)" (string-join exited-sibs ", "))
                      "")))
           (t
            (format "ERROR: Buffer '%s' does not exist." actual-name))))
      (let* ((task-id (macher-agent-generate-uuid))
             (a2a-payload (macher-agent-make-a2a-payload
                           :schema-version macher-agent-a2a-schema-version
                           :transit-type :peer-to-peer
                           :type 'SEND_MESSAGE
                           :task-id task-id
                           :target-buffer actual-name
                           :parent-context context
                           :shared-state (list :task-id task-id)
                           :payload (list :instructions message)
                           :metadata (list :buffer_name actual-name
                                           :sender-name sender-name
                                           :background t
                                           :suppress-patch t))))
        (macher-agent-a2a-dispatch (list a2a-payload) nil context)
        (format "SYSTEM: Message successfully dispatched to %s." actual-name)))))

(defun macher-agent-wait-for-peer-message (resolve-fn &optional context)
  "Pop next queued peer message or suspend current buffer until one arrives.
Invokes RESOLVE-FN with the formatted message using optional CONTEXT.
Applies bounded timeout `macher-agent-wait-message-timeout' and registers
cancel-scope cleanup so aborting or peer death never hangs.  Rejects
blocking waits when the caller still owns live detached CLIs, an active
sub-agent batch, or undelivered queued push results."
  (let* ((fsm (macher-agent-get-active-fsm))
         (resolved-ctx (or (macher-agent-resolve-context context)
                           (macher-agent-resolve-context (current-buffer))))
         (target-buf (or (when fsm
                           (or (ignore-errors (plist-get (gptel-fsm-info fsm) :buffer))
                               (when (fboundp 'gptel-fsm-buffer)
                                 (ignore-errors (funcall (symbol-function 'gptel-fsm-buffer) fsm)))))
                         (when (and resolved-ctx (fboundp 'macher-agent-context-owner-buffer))
                           (macher-agent-context-owner-buffer resolved-ctx))
                         (current-buffer))))
    (with-current-buffer target-buf
      (let* ((ctx (macher-agent-resolve-context target-buf))
             (session (when (macher-agent-valid-context-p ctx)
                        (macher-agent-context-session ctx)))
             (unit (macher-agent-unit-ensure target-buf))
             (queue (or (bound-and-true-p macher-agent-message-queue)
                        (when session
                          (macher-agent-session-message-queue session)))))
        (cond
         ((consp queue)
          (let* ((msg (car queue))
                 (rest-queue (cdr queue))
                 (senders (bound-and-true-p macher-agent-message-senders))
                 (sender-name (car-safe senders))
                 (rest-senders (cdr-safe senders)))
            (setq-local macher-agent-message-queue rest-queue)
            (setq-local macher-agent-message-senders rest-senders)
            (when session
              (setf (macher-agent-session-message-queue session) rest-queue))
            (macher-agent-unit-set-state target-buf 'running)
            (funcall resolve-fn
                     (macher-agent--format-peer-message msg sender-name))))
         ((macher-agent-unit-has-async-pending-p unit)
          (funcall resolve-fn
                   (format "ERROR: Cannot call wait_for_message while your own background operation(s) (%s) are still running or queued for push. Stop calling tools and reply briefly in plain text so your turn ends and the background result is pushed automatically."
                           (macher-agent-unit--pending-async-labels unit))))
         (t
          (let* ((bname (buffer-name target-buf))
                 (resolved nil)
                 (scope (when (macher-agent-cancel-scope-p macher-agent-active-cancel-scope)
                          macher-agent-active-cancel-scope))
                 (cancel-fn nil)
                 (timeout-secs macher-agent-wait-message-timeout)
                 (arm-wait-timer nil)
                 (finish-wait
                  (lambda (formatted-msg)
                    (unless resolved
                      (setq resolved t)
                      (macher-agent-pop-wake-callback bname)
                      (when (and scope cancel-fn)
                        (macher-agent-cancel-scope-unregister scope cancel-fn))
                      (setf (macher-agent-unit-wait-timer unit)
                            (macher-agent-unit--cancel-timer-slot
                             (macher-agent-unit-wait-timer unit)))
                      (if (buffer-live-p target-buf)
                          (with-current-buffer target-buf
                            (when (eq (macher-agent-unit-state unit) 'waiting-msg)
                              (macher-agent-unit-set-state target-buf 'running))
                            (funcall resolve-fn formatted-msg))
                        (funcall resolve-fn formatted-msg))))))
            (macher-agent-unit-set-state target-buf 'waiting-msg)
            (setq cancel-fn
                  (lambda ()
                    (unless resolved
                      (setq resolved t)
                      (macher-agent-pop-wake-callback bname)
                      (setf (macher-agent-unit-wait-timer unit)
                            (macher-agent-unit--cancel-timer-slot
                             (macher-agent-unit-wait-timer unit))))))
            (when scope
              (macher-agent-cancel-scope-register scope cancel-fn))
            (setq arm-wait-timer
                  (lambda ()
                    (setf (macher-agent-unit-wait-timer unit)
                          (macher-agent-unit--cancel-timer-slot
                           (macher-agent-unit-wait-timer unit)))
                    (when (and (not resolved)
                               (numberp timeout-secs)
                               (> timeout-secs 0))
                      (setf (macher-agent-unit-wait-timer unit)
                            (run-at-time
                             timeout-secs nil
                             (lambda ()
                               (setf (macher-agent-unit-wait-timer unit) nil)
                               (unless resolved
                                 (let* ((bref (and (buffer-live-p target-buf)
                                                   (macher-agent-unit-batch-ref unit)))
                                        (has-active-sibling
                                         (and (macher-agent-plist-p bref)
                                              (not (plist-get bref :cancelled))
                                              (not (plist-get bref :cleared))
                                              (cl-some
                                               (lambda (child)
                                                 (let ((cbuf (if (bufferp child)
                                                                 child
                                                               (get-buffer (format "%s" child)))))
                                                   (and (bufferp cbuf)
                                                        (buffer-live-p cbuf)
                                                        (not (eq cbuf target-buf))
                                                        (macher-agent--unit-actively-working-p cbuf))))
                                               (plist-get bref :children)))))
                                   (if has-active-sibling
                                       (funcall arm-wait-timer)
                                     (funcall finish-wait
                                              (format "ERROR: Timed out after %.1fs waiting for peer message."
                                                      (float timeout-secs))))))))))))
            (funcall arm-wait-timer)
            (macher-agent-register-wake-callback
             bname
             (lambda (result &optional raw sender-name)
               (funcall finish-wait
                        (cond
                         ((not (buffer-live-p target-buf))
                          (format "ERROR: Waiting buffer '%s' was closed before message delivery."
                                  (or bname "unknown")))
                         (raw result)
                         (t
                          (macher-agent--format-peer-message result sender-name))))))
            (when-let* ((bref (macher-agent-unit-batch-ref unit)))
              (macher-agent--schedule-batch-deadlock-check bref)))))))))

;;; Hook and Scheduled Triggers

(defvar macher-agent--triggers (make-hash-table :test 'equal)
  "Registry of active hook and scheduled timer triggers.")

(defun macher-agent--live-fsm-for-buffer (buf)
  "Return the active `gptel' FSM for BUF, or nil when idle or parked."
  (when (and (bufferp buf) (buffer-live-p buf))
    (or (when-let* ((entry
                     (cl-find-if
                      (lambda (e)
                        (and (not (and (consp (car e))
                                       (eq (caar e) 'macher-agent-cancel-scope)))
                             (let* ((fsm (cadr e))
                                    (info (and (fboundp 'gptel-fsm-info)
                                               (ignore-errors (gptel-fsm-info fsm)))))
                               (and (macher-agent-plist-p info)
                                    (eq (plist-get info :buffer) buf)))))
                      (bound-and-true-p gptel--request-alist))))
          (cadr entry))
        (with-current-buffer buf
          (or (let ((af (bound-and-true-p macher-agent-active-fsm)))
                (when (and af
                           (fboundp 'gptel-fsm-state)
                           (not (memq (ignore-errors (gptel-fsm-state af))
                                      '(DONE ERRS ABRT nil))))
                  af))
              (and (fboundp 'gptel--fsm-live-p)
                   (ignore-errors (gptel--fsm-live-p))
                   (bound-and-true-p gptel--fsm-last)))))))

(defun macher-agent--trailing-footer-start ()
  "Return the buffer position where a trailing file-local footer starts, or nil."
  (or (when-let* ((html-footer (macher-agent--find-trailing-html-local-var-blocks)))
        (plist-get html-footer :start))
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (point-max))
          (skip-chars-backward " \t\r\n")
          (let ((limit (max (point-min) (- (point) 3000))))
            (when (re-search-backward "^[ \t]*[^\n]*Local Variables:[ \t]*$" limit t)
              (let ((beg (match-beginning 0)))
                (when (save-excursion
                        (goto-char (match-end 0))
                        (re-search-forward "^[ \t]*[^\n]*End:[ \t]*$" (point-max) t))
                  beg))))))))

(defun macher-agent--insert-at-prompt (message)
  "Insert MESSAGE cleanly at the trailing prompt, above any Local Variables footer.
Returns the buffer position right after the inserted prompt."
  (save-restriction
    (widen)
    (let* ((footer-start (macher-agent--trailing-footer-start))
           (footer-marker (when footer-start (copy-marker footer-start t))))
      (unwind-protect
          (progn
            (if footer-marker
                (progn
                  (goto-char footer-marker)
                  (skip-chars-backward " \t\r\n"))
              (goto-char (point-max)))
            (let* ((prefix (when (fboundp 'gptel-prompt-prefix-string)
                             (gptel-prompt-prefix-string)))
                   (cur-line (buffer-substring-no-properties (line-beginning-position) (point)))
                   (at-empty-prefix (and (stringp prefix)
                                         (not (string-empty-p prefix))
                                         (string= (string-trim cur-line)
                                                  (string-trim prefix))))
                   (clean-msg (propertize message 'gptel nil 'front-sticky nil)))
              (if at-empty-prefix
                  (progn
                    ;; Consume any trailing spaces on the empty prefix line before inserting.
                    (delete-region (point) (line-end-position))
                    (unless (or (bolp) (eq (char-before) ?\s))
                      (insert (propertize " " 'gptel nil 'front-sticky nil)))
                    (insert clean-msg (propertize "\n" 'gptel nil 'front-sticky nil)))
                (unless (or (bobp) (looking-back "\n\n" (max (point-min) (- (point) 2))))
                  (insert (propertize (if (bolp) "\n" "\n\n") 'gptel nil 'front-sticky nil)))
                (when (and (stringp prefix) (not (string-empty-p prefix)))
                  (insert (propertize prefix 'gptel nil 'front-sticky nil)))
                (insert clean-msg (propertize "\n" 'gptel nil 'front-sticky nil))))
            (let ((prompt-end (point)))
              (when (and footer-marker (marker-position footer-marker))
                ;; Keep a clean blank line separating prompt text from the footer.
                (let ((gap (buffer-substring-no-properties prompt-end footer-marker)))
                  (when (not (string-match-p "\n" gap))
                    (save-excursion
                      (goto-char prompt-end)
                      (insert (propertize "\n" 'gptel nil 'front-sticky nil))))))
              (goto-char prompt-end)
              prompt-end))
        (when footer-marker
          (set-marker footer-marker nil))))))

(defun macher-agent--deliver-trigger-peer (target-name message &optional sender-label context)
  "Deliver peer MESSAGE to TARGET-NAME from a temporary SENDER-LABEL buffer.
Uses optional CONTEXT (nil avoids unrelated VFS sync)."
  (let ((tmp (generate-new-buffer (or sender-label "*trigger*"))))
    (unwind-protect
        (with-current-buffer tmp
          (macher-agent-send-peer-message target-name message context))
      (when (buffer-live-p tmp)
        (let ((kill-buffer-query-functions nil))
          (kill-buffer tmp))))))

(cl-defun macher-agent-trigger-buffer (buffer-name message
                                                   &key (auto-send t)
                                                   (when-busy 'steer)
                                                   (steer-prefix nil)
                                                   (sender-label "*trigger*")
                                                   (context nil)
                                                   (defer-send t)
                                                   (allow-idle-subagent nil))
  "Deliver MESSAGE to `gptel-mode' BUFFER-NAME based on its runtime state.
Returns a status keyword:
- `:woke-waiter' when BUFFER-NAME was waiting in `wait_for_message'.
- `:steered-fsm', `:queued-peer', or `:skipped-busy' when an FSM is live.
- `:prompt-sent' or `:prompt-inserted' when idle in `gptel-mode'.
- `:skipped-subagent-idle' when an unassigned sub-agent lacks a task-id.
- `:skipped-read-only' when the target buffer is read-only.
- nil when BUFFER-NAME is not live or `gptel-mode' is inactive.
Keyword arguments: AUTO-SEND, WHEN-BUSY (`steer', `queue', `ignore'),
STEER-PREFIX, SENDER-LABEL, CONTEXT, DEFER-SEND, and ALLOW-IDLE-SUBAGENT."
  (let* ((actual-name (or (ignore-errors (macher-agent-resolve-buffer-name buffer-name))
                          buffer-name))
         (target-buf (or (and (bufferp buffer-name) (buffer-live-p buffer-name) buffer-name)
                         (get-buffer buffer-name)
                         (get-buffer actual-name))))
    (when (and target-buf (buffer-live-p target-buf))
      (let ((bname (buffer-name target-buf)))
        (when (with-current-buffer target-buf
                (bound-and-true-p gptel-mode))
          (let* ((wake-cb (macher-agent-get-wake-callback bname))
                 (live-fsm (unless wake-cb
                             (macher-agent--live-fsm-for-buffer target-buf))))
            (cond
             (wake-cb
              (macher-agent--deliver-trigger-peer bname message sender-label context)
              :woke-waiter)
             (live-fsm
              (pcase when-busy
                ('ignore :skipped-busy)
                ('queue
                 (macher-agent--deliver-trigger-peer bname message sender-label context)
                 :queued-peer)
                (_
                 (let* ((info (and (fboundp 'gptel-fsm-info) (gptel-fsm-info live-fsm)))
                        (existing (when info (plist-get info :steering-message)))
                        (steer-text (if (stringp steer-prefix)
                                        (concat steer-prefix message)
                                      message))
                        (existing-str (cond
                                       ((stringp existing) existing)
                                       ((and (listp existing) existing)
                                        (mapconcat #'identity existing "\n"))
                                       (t nil)))
                        (updated (if (and existing-str (not (string-empty-p existing-str)))
                                     (concat existing-str "\n" steer-text)
                                   steer-text)))
                   (when info
                     (plist-put info :steering-message updated)
                     ;; Attach one-shot :post fallback so steering is not lost if
                     ;; the active request completes without another tool turn.
                     (unless (plist-get info :macher-agent-steer-fallback)
                       (plist-put info :macher-agent-steer-fallback t)
                       (let ((fallback-fn
                              (lambda (req-info)
                                (when-let* ((leftover (plist-get req-info :steering-message)))
                                  (plist-put req-info :steering-message nil)
                                  (let ((fsm-st (and (fboundp 'gptel-fsm-state)
                                                     (ignore-errors (gptel-fsm-state live-fsm))))
                                        (text (if (listp leftover)
                                                  (mapconcat #'identity leftover "\n")
                                                leftover)))
                                    (when (and (not (memq fsm-st '(ERRS ABRT)))
                                               (not (plist-get req-info :error))
                                               (stringp text)
                                               (not (string-empty-p text)))
                                      (run-at-time
                                       0 nil
                                       (lambda ()
                                         (ignore-errors
                                           (macher-agent-trigger-buffer
                                            bname text
                                            :auto-send auto-send
                                            :when-busy when-busy
                                            :sender-label sender-label
                                            :context context
                                            :defer-send defer-send
                                            :allow-idle-subagent allow-idle-subagent))))))))))
                         (plist-put info :post (cons fallback-fn (plist-get info :post))))))
                   :steered-fsm))))
             ((with-current-buffer target-buf
                (and (not allow-idle-subagent)
                     (memq (macher-agent-unit-lifecycle-of target-buf) '(task parent-turn))
                     (null (bound-and-true-p macher-agent-current-task-id))))
              :skipped-subagent-idle)
             ((with-current-buffer target-buf buffer-read-only)
              :skipped-read-only)
             (t
              (let ((prompt-end-m
                     (with-current-buffer target-buf
                       (copy-marker (macher-agent--insert-at-prompt message)))))
                (if (not auto-send)
                    (progn
                      (set-marker prompt-end-m nil)
                      :prompt-inserted)
                  (let ((send-fn
                         (lambda ()
                           (unwind-protect
                               (when (buffer-live-p target-buf)
                                 (with-current-buffer target-buf
                                   (when (marker-position prompt-end-m)
                                     (goto-char prompt-end-m))
                                   (condition-case err
                                       (if (fboundp 'macher-agent-send)
                                           (macher-agent-send)
                                         (when (fboundp 'gptel-send)
                                           (gptel-send)))
                                     (error
                                      (message "Macher-Agent trigger send error in %s: %s"
                                               bname (error-message-string err))))))
                             (set-marker prompt-end-m nil)))))
                    (if defer-send
                        (run-at-time 0 nil send-fn)
                      (funcall send-fn)))
                  :prompt-sent))))))))))

(defun macher-agent--trigger-resolve-message (message hook-args)
  "Evaluate MESSAGE string or function against HOOK-ARGS."
  (condition-case err
      (let ((text (if (functionp message)
                      (apply message hook-args)
                    message)))
        (when (and (stringp text) (not (string-empty-p text)))
          text))
    (error
     (message "Macher-Agent trigger message error: %s" (error-message-string err))
     nil)))

(cl-defun macher-agent-attach-hook-trigger (hook buffer-name message
                                                 &key (auto-send t)
                                                 (when-busy 'steer)
                                                 depth local)
  "Attach a trigger on HOOK delivering MESSAGE to BUFFER-NAME.
Replaces any previous trigger for the same HOOK, BUFFER-NAME, and LOCAL
buffer.  Automatically detaches if the local buffer is killed."
  (macher-agent-detach-hook-trigger hook buffer-name local)
  (let* ((local-buf (when local (current-buffer)))
         (key (list :hook hook buffer-name local-buf))
         (fn (lambda (&rest hook-args)
               (when-let* ((text (macher-agent--trigger-resolve-message message hook-args)))
                 (condition-case err
                     (macher-agent-trigger-buffer
                      buffer-name text :auto-send auto-send :when-busy when-busy)
                   (error
                    (message "Macher-Agent hook trigger error (%s -> %s): %s"
                             hook buffer-name (error-message-string err)))))))
         (cleanup (when (buffer-live-p local-buf)
                    (lambda ()
                      (remhash key macher-agent--triggers)))))
    (puthash key (list :kind 'hook :hook hook :fn fn :local-buf local-buf :cleanup cleanup)
             macher-agent--triggers)
    (add-hook hook fn depth local)
    (when cleanup
      (with-current-buffer local-buf
        (add-hook 'kill-buffer-hook cleanup nil t)))
    fn))

(defun macher-agent-detach-hook-trigger (hook buffer-name &optional local)
  "Remove the trigger on HOOK previously attached for BUFFER-NAME.
When LOCAL is non-nil, detach from the current buffer's local hook."
  (let* ((local-buf (when local (current-buffer)))
         (key (list :hook hook buffer-name local-buf))
         (entry (gethash key macher-agent--triggers)))
    (when entry
      (let ((fn (plist-get entry :fn))
            (cleanup (plist-get entry :cleanup)))
        (if (buffer-live-p local-buf)
            (with-current-buffer local-buf
              (remove-hook hook fn t)
              (when cleanup
                (remove-hook 'kill-buffer-hook cleanup t)))
          (unless local
            (remove-hook hook fn nil))))
      (remhash key macher-agent--triggers)
      t)))

(defun macher-agent--resolve-schedule-time (time &optional repeat now)
  "Resolve clock-of-day string TIME to its next future occurrence.
Non-clock TIME values (numbers, relative durations, nil, t, or encoded
times) are returned unchanged.  REPEAT is the repeat interval in seconds.
Optional NOW overrides `current-time' for deterministic testing."
  (if (and (stringp time)
           (not (timer-duration time)))
      (progn
        (require 'diary-lib)
        (let ((hhmm (and (fboundp 'diary-entry-time)
                         (diary-entry-time time))))
          (if (or (null hhmm) (< hhmm 0))
              time
            (let* ((ref (or now (current-time)))
                   (dec (decode-time ref))
                   (min (% hhmm 100))
                   (hour (/ hhmm 100))
                   (day (decoded-time-day dec))
                   (month (decoded-time-month dec))
                   (year (decoded-time-year dec))
                   (candidate (encode-time (list 0 min hour day month year nil -1 nil))))
              (when (not (time-less-p ref candidate))
                (if (or (null repeat) (= repeat 86400))
                    (setq candidate
                          (encode-time (list 0 min hour (1+ day) month year nil -1 nil)))
                  (let ((step (max 1 repeat)))
                    (while (not (time-less-p ref candidate))
                      (setq candidate (time-add candidate step))))))
              candidate))))
    time))

(defcustom macher-agent-oneshot-trigger-max-per-buffer 8
  "Maximum number of active agent-scheduled one-shot triggers per buffer."
  :type 'integer
  :group 'macher-agent)

(defcustom macher-agent-oneshot-trigger-min-seconds 1.0
  "Minimum delay in seconds for agent-scheduled one-shot triggers."
  :type 'number
  :group 'macher-agent)

(cl-defun macher-agent-schedule-trigger (id buffer-name message time
                                            &key repeat
                                            (auto-send t)
                                            (when-busy 'steer)
                                            (open-file nil)
                                            (auto-cancel nil)
                                            (delivery 'buffer)
                                            (inline-skills nil)
                                            (label nil))
  "Schedule trigger ID delivering MESSAGE to BUFFER-NAME at TIME.
TIME and REPEAT follow `run-at-time', except clock-of-day strings such as
\"00:00\" that have already passed today automatically roll forward to
their next future occurrence instead of firing immediately.  Replaces any
existing trigger with the same ID.  When OPEN-FILE is a file path and
BUFFER-NAME is not open yet, visits OPEN-FILE (activating `gptel-mode' if
needed) before triggering.  When AUTO-CANCEL is non-nil, cancels the timer
if BUFFER-NAME is killed or no longer live.  DELIVERY controls how MESSAGE
is delivered: `buffer' (default) inserts via `macher-agent-trigger-buffer',
while `wire-push' enqueues a wire-only push wake via
`macher-agent-unit-enqueue-push' preserving optional INLINE-SKILLS and LABEL."
  (macher-agent-cancel-trigger id)
  (let* ((key (list :timer id))
         (resolved-time (macher-agent--resolve-schedule-time time repeat))
         (target-buf (get-buffer buffer-name))
         (captured-skills (copy-sequence inline-skills))
         (display-label (or label (format "%s" id)))
         (timer nil)
         (cleanup (when (and auto-cancel (buffer-live-p target-buf))
                    (lambda ()
                      (macher-agent-cancel-trigger id))))
         (fire-fn
          (lambda ()
            (condition-case err
                (let ((target (or (get-buffer buffer-name)
                                  (when (and (stringp open-file) (file-exists-p open-file))
                                    (let ((b (find-file-noselect open-file)))
                                      (with-current-buffer b
                                        (unless (bound-and-true-p gptel-mode)
                                          (when (fboundp 'gptel-mode) (gptel-mode 1))))
                                      b)))))
                  (cond
                   ((and target (buffer-live-p target))
                    (when-let* ((text (macher-agent--trigger-resolve-message message nil)))
                      (if (eq delivery 'wire-push)
                          (macher-agent-unit-enqueue-push
                           target display-label text :trigger captured-skills)
                        (macher-agent-trigger-buffer
                         target text :auto-send auto-send :when-busy when-busy))))
                   (auto-cancel
                    (macher-agent-cancel-trigger id))))
              (error
               (message "Macher-Agent scheduled trigger '%s' error: %s"
                        id (error-message-string err)))))))
    (setq timer (run-at-time resolved-time repeat fire-fn))
    (puthash key (list :kind 'timer
                       :timer timer
                       :buffer-name buffer-name
                       :delivery delivery
                       :target-buf (when (buffer-live-p target-buf) target-buf)
                       :cleanup cleanup)
             macher-agent--triggers)
    (when cleanup
      (with-current-buffer target-buf
        (add-hook 'kill-buffer-hook cleanup nil t)))
    timer))

(defun macher-agent--validate-oneshot-time (time &optional now)
  "Validate agent-supplied one-shot TIME relative to optional NOW.
Returns `(RESOLVED-TIME . DELTA-SECONDS)' on success or `(nil . ERROR)'."
  (let ((min-sec (if (and (numberp macher-agent-oneshot-trigger-min-seconds)
                          (> macher-agent-oneshot-trigger-min-seconds 0))
                     (float macher-agent-oneshot-trigger-min-seconds)
                   1.0))
        (ref (or now (current-time))))
    (cond
     ((numberp time)
      (if (< (float time) min-sec)
          (cons nil (format "ERROR: Trigger delay must be at least %.1fs." min-sec))
        (cons (float time) (float time))))
     ((and (stringp time) (not (string-empty-p (string-trim time))))
      (let ((clean (string-trim time)))
        (cond
         ((string-match-p "\\`[0-9]+\\(?:\\.[0-9]+\\)?\\'" clean)
          (let ((secs (string-to-number clean)))
            (if (< (float secs) min-sec)
                (cons nil (format "ERROR: Trigger delay must be at least %.1fs." min-sec))
              (cons (float secs) (float secs)))))
         ((when-let* ((dur (timer-duration clean)))
            (if (< (float dur) min-sec)
                (cons nil (format "ERROR: Trigger delay must be at least %.1fs." min-sec))
              (cons clean (float dur)))))
         (t
          (let ((resolved (macher-agent--resolve-schedule-time clean nil ref)))
            (if (equal resolved clean)
                (cons nil
                      (format "ERROR: Invalid time '%s'. Use a relative duration (e.g. \"30 sec\", \"5 min\", \"2 hours\") or 24h clock time (e.g. \"14:30\")."
                              clean))
              (let ((delta (float-time (time-subtract resolved ref))))
                (if (< delta min-sec)
                    (cons nil (format "ERROR: Trigger time '%s' is less than %.1fs away." clean min-sec))
                  (cons resolved delta)))))))))
     (t
      (cons nil "ERROR: `time' must be a non-empty duration or clock-of-day string.")))))

(defun macher-agent--count-active-buffer-timers (buffer-name &optional exclude-id)
  "Count active pending timers in `macher-agent--triggers' for BUFFER-NAME.
Excludes timer with registry ID matching optional EXCLUDE-ID."
  (let ((count 0)
        (active-timers (bound-and-true-p timer-list)))
    (maphash
     (lambda (key entry)
       (when (and (eq (plist-get entry :kind) 'timer)
                  (equal (plist-get entry :buffer-name) buffer-name)
                  (not (and exclude-id (equal (cadr key) exclude-id))))
         (let ((tmr (plist-get entry :timer)))
           (when (and (timerp tmr) (memq tmr active-timers))
             (setq count (1+ count))))))
     macher-agent--triggers)
    count))

(defun macher-agent-schedule-oneshot-trigger (time comment &optional id context)
  "Schedule an agent-initiated wire-push one-shot trigger on caller's buffer.
TIME is a relative duration or 24h clock-of-day string, COMMENT is the
reminder text delivered back as a wire-only push wake, optional ID names
the trigger within the caller buffer (overwriting any prior trigger with
the same ID), and optional CONTEXT resolves the caller buffer."
  (let* ((ctx (or (when (macher-agent-valid-context-p context) context)
                  (macher-agent-resolve-context (current-buffer))))
         (fsm (macher-agent-get-active-fsm))
         (target-buf (or (when (macher-agent-valid-context-p ctx)
                           (let ((ob (macher-agent-context-owner-buffer ctx)))
                             (when (and (bufferp ob) (buffer-live-p ob)) ob)))
                         (when fsm
                           (let ((b (ignore-errors (plist-get (gptel-fsm-info fsm) :buffer))))
                             (when (and (bufferp b) (buffer-live-p b)) b)))
                         (current-buffer))))
    (cond
     ((not (and (bufferp target-buf) (buffer-live-p target-buf)))
      "ERROR: Caller buffer is no longer live.")
     ((macher-agent-unit-disposed-p target-buf)
      "ERROR: Cannot schedule a one-shot trigger on a disposed buffer.")
     ((not (eq (macher-agent-unit-lifecycle-of target-buf) 'session))
      "ERROR: Only persistent session buffers can schedule one-shot triggers (ephemeral task/parent-turn sub-agents are disposed before future triggers fire).")
     ((not (and (stringp comment) (not (string-empty-p (string-trim comment)))))
      "ERROR: `comment' must be a non-empty string.")
     (t
      (let* ((clean-comment (string-trim comment))
             (parsed (macher-agent--validate-oneshot-time time)))
        (if (null (car parsed))
            (cdr parsed)
          (let* ((resolved-time (car parsed))
                 (delta (cdr parsed))
                 (bname (buffer-name target-buf))
                 (clean-id (if (and (stringp id) (not (string-empty-p (string-trim id))))
                               (string-trim id)
                             (format "oneshot-%s" (substring (macher-agent-generate-uuid) 0 8))))
                 (scoped-id (format "%s::%s" bname clean-id))
                 (max-allowed (if (and (integerp macher-agent-oneshot-trigger-max-per-buffer)
                                       (> macher-agent-oneshot-trigger-max-per-buffer 0))
                                  macher-agent-oneshot-trigger-max-per-buffer
                                8))
                 (active-count (macher-agent--count-active-buffer-timers bname scoped-id)))
            (if (>= active-count max-allowed)
                (format "ERROR: Maximum of %d active one-shot triggers already scheduled for %s."
                        max-allowed bname)
              (let* ((af (or (buffer-local-value 'macher-agent-active-fsm target-buf) fsm))
                     (af-info (and af (fboundp 'gptel-fsm-info)
                                   (ignore-errors (gptel-fsm-info af))))
                     (inline-skills (copy-sequence (and (macher-agent-plist-p af-info)
                                                        (plist-get af-info :inline-skills))))
                     (tmr (macher-agent-schedule-trigger
                           scoped-id bname clean-comment resolved-time
                           :repeat nil
                           :auto-cancel t
                           :delivery 'wire-push
                           :inline-skills inline-skills
                           :label clean-id))
                     (fire-time (when (timerp tmr) (timer--time tmr))))
                (format "SUCCESS: Scheduled one-shot trigger '%s' for %s (in %s)."
                        clean-id
                        (if fire-time
                            (format-time-string "%Y-%m-%d %H:%M:%S %Z" fire-time)
                          (format "%s" time))
                        (if (< delta 10.0)
                            (format "%.1fs" delta)
                          (format "%.0fs" delta))))))))))))

;;;###autoload
(defun macher-agent-list-triggers ()
  "Display and return a summary of all registered Macher-Agent triggers."
  (interactive)
  (let ((rows nil)
        (now (current-time)))
    (maphash
     (lambda (key entry)
       (pcase (plist-get entry :kind)
         ('timer
          (let* ((tmr (plist-get entry :timer))
                 (next (when (timerp tmr) (timer--time tmr)))
                 (delta (when next (float-time (time-subtract next now))))
                 (rep (when (timerp tmr) (timer--repeat-delay tmr))))
            (push (format "[timer] %S -> %s | next: %s (in %.0fs) | repeat: %s"
                          (cadr key)
                          (plist-get entry :buffer-name)
                          (if next (format-time-string "%Y-%m-%d %H:%M:%S %Z" next) "unknown")
                          (or delta 0)
                          (if rep (format "%ss" rep) "once"))
                  rows)))
         ('hook
          (push (format "[hook] %S -> %s%s"
                        (plist-get entry :hook)
                        (nth 2 key)
                        (if-let* ((lb (plist-get entry :local-buf)))
                            (format " (local: %s)" (if (buffer-live-p lb) (buffer-name lb) "dead"))
                          ""))
                rows))))
     macher-agent--triggers)
    (let ((out (if rows (string-join (sort rows #'string<) "\n") "No active triggers.")))
      (when (called-interactively-p 'any)
        (message "%s" out))
      out)))

(defun macher-agent-cancel-trigger (id)
  "Cancel and unregister scheduled trigger ID."
  (let* ((key (list :timer id))
         (entry (gethash key macher-agent--triggers)))
    (when entry
      (when-let* ((tmr (plist-get entry :timer)))
        (when (timerp tmr)
          (cancel-timer tmr)))
      (when-let* ((cleanup (plist-get entry :cleanup))
                  (tbuf (plist-get entry :target-buf))
                  ((buffer-live-p tbuf)))
        (with-current-buffer tbuf
          (remove-hook 'kill-buffer-hook cleanup t)))
      (remhash key macher-agent--triggers)
      t)))

(provide 'macher-agent-orchestration)
;;; macher-agent-orchestration.el ends here
