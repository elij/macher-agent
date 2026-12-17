;;; macher-agent-gptel.el --- Clean gptel boundary -*- lexical-binding: t; -*-

;;; Commentary:

;; Clean gptel boundary implementation for Macher Agent.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'rx)
(eval-and-compile
  (require 'gv))
(require 'gptel)

(defvar gptel--request-alist)
(require 'macher-agent-core)
(require 'macher-agent-presets)

(declare-function project-current "project" (&optional maybe-prompt dir))
(declare-function vc-root-dir "vc-hooks" ())
(declare-function gptel--create-prompt-buffer "gptel-request" (&optional prompt-end))
(declare-function gptel--parse-buffer "gptel-request" (backend max-entries))
(declare-function gptel--parse-list "gptel-request" (backend prompt-list))
(declare-function gptel--parse-list-and-insert "gptel-request" (prompts))
(declare-function gptel--model-request-params "gptel-request" (model))
(declare-function gptel--request-data "gptel-request" (backend prompts))
(declare-function gptel--inject-prompt "gptel-request" (backend data new-prompt &optional position))
(declare-function gptel-prompt-prefix-string "gptel" ())
(declare-function gptel--restore-props "gptel" (bounds-alist))

(defvar gptel-system-prompt)
(defvar gptel-directives)
(defvar gptel--preset)
(defvar gptel--bounds)
(defvar gptel--tool-names)
(defvar gptel--backend-name)
(defvar gptel--known-presets)
(defvar gptel--known-tools)
(defvar gptel--known-backends)
(defvar gptel--num-messages-to-send)
(defvar gptel-track-response)
(defvar gptel-save-state-hook)
(defvar gptel-prompt-prefix-alist)
(defvar gptel-include-reasoning)
(defvar gptel-include-tool-results)
(defvar gptel-context)
(defvar gptel-stream)
(defvar gptel-use-curl)
(defvar gptel-use-tools)
(defvar gptel-tools)
(defvar gptel-temperature)
(defvar gptel-max-tokens)
(defvar gptel--request-params)

(defvar-local macher-agent--is-restored-session nil
  "Track whether current buffer is restored from a saved state.")

(cl-defstruct macher-agent-transmission-state
  "Transmission pipeline state for compiling a gptel request."
  target-buffer
  presets
  skills
  redirected-skill
  backend
  model
  temperature
  max-tokens
  request-params
  disable-local-tools
  tools
  known-presets
  base-prompt
  directives
  compiled-prompt
  redirect-prompt
  context
  plugins
  (consume-boot-directive t))

(defcustom macher-agent-prompt-transformers
  '(macher-agent-transformer-deduplicate-tools)
  "List of transformer functions to clean buffer prior to transmission."
  :type '(repeat function)
  :group 'macher-agent)

(defcustom macher-agent-max-duplicate-tools 2
  "Maximum number of identical tool calls to retain in context history."
  :type 'integer
  :group 'macher-agent)

(defun macher-agent-turn-request-stop (buf reason &optional fsm)
  "Record stop REASON (`:submit' or `:replace-all') on BUF for `TRET->DONE'.
When REASON is `:submit', transitions BUF's unit to `deactivating'.
Uses optional FSM or BUF's `macher-agent-active-fsm'."
  (cl-assert (memq reason '(:submit :replace-all)) nil
             "Invalid turn stop reason: %S" reason)
  (when (and (bufferp buf) (buffer-live-p buf))
    (let ((u (macher-agent-unit-ensure buf)))
      (cl-pushnew reason (macher-agent-unit-stop-reasons u) :test #'eq)
      (when (eq reason :submit)
        (macher-agent-unit-set-state buf 'deactivating))
      (when-let* ((active (or fsm
                              (buffer-local-value 'macher-agent-active-fsm buf)
                              (macher-agent-get-active-fsm))))
        (macher-agent-install-tret-done-edge active))
      u)))

(defun macher-agent-turn-clear-stop (buf reason)
  "Remove stop REASON from BUF's unit stop reasons."
  (when (and (bufferp buf) (buffer-live-p buf))
    (let ((u (macher-agent-unit-ensure buf)))
      (setf (macher-agent-unit-stop-reasons u)
            (delq reason (macher-agent-unit-stop-reasons u))))))

(defun macher-agent--tret-should-stop-p (info)
  "Unified `TRET -> DONE' stop arbiter for FSM INFO (`TurnLifecycle.tla').
Stops on `:submit' (or staged submission), or on `:replace-all' when no
active delegated sub-agent task awaits `submit_task_result'.  When a
sub-agent triggers `:replace-all' without `:submit', clears `:replace-all'
and continues the turn so the sub-agent can still submit its result."
  (when-let* ((buf (and (macher-agent-plist-p info) (plist-get info :buffer)))
              ((buffer-live-p buf)))
    (let* ((u (macher-agent-unit-ensure buf))
           (reasons (macher-agent-unit-stop-reasons u))
           (staged (buffer-local-value 'macher-agent-staged-submission buf))
           (has-active-task
            (with-current-buffer buf
              (or (bound-and-true-p macher-agent-routing-stack)
                  (bound-and-true-p macher-agent-current-task-id)))))
      (cond
       ((or staged (memq :submit reasons))
        (plist-put info :tool-use nil)
        (plist-put info :tool-result nil)
        t)
       ((and (memq :replace-all reasons) (not has-active-task))
        (plist-put info :tool-use nil)
        (plist-put info :tool-result nil)
        t)
       ((memq :replace-all reasons)
        (setf (macher-agent-unit-stop-reasons u)
              (delq :replace-all (macher-agent-unit-stop-reasons u)))
        nil)
       (t nil)))))

(defun macher-agent--sanitize-tool-result-entries (tool-results info)
  "Ensure each `(TOOL ARGS RESULT)' in TOOL-RESULTS holds a `gptel-tool'.
Correlates nil tool slots against `:tool-use' in FSM INFO."
  (let ((tool-use (and (macher-agent-plist-p info) (plist-get info :tool-use))))
    (mapcar
     (lambda (entry)
       (if (or (not (consp entry)) (gptel-tool-p (car entry)))
           entry
         (let* ((args (nth 1 entry))
                (result (nth 2 entry))
                (matched-tu
                 (or (cl-find-if (lambda (tu)
                                   (and (equal (plist-get tu :args) args)
                                        (equal (plist-get tu :result) result)))
                                 tool-use)
                     (cl-find-if (lambda (tu)
                                   (equal (plist-get tu :result) result))
                                 tool-use)
                     (car tool-use)))
                (tname (or (and (listp matched-tu) (plist-get matched-tu :name))
                           "unknown_tool")))
           (list (gptel-make-tool
                  :name (format "%s" tname)
                  :description "Blocked or unavailable tool"
                  :function #'ignore
                  :include t)
                 args
                 result))))
     tool-results)))

(defun macher-agent-sanitize-fsm-tool-results (fsm)
  "Sanitise `:tools' and `:tool-result' on FSM before `TRET' display handlers."
  (when (and fsm (fboundp 'gptel-fsm-info))
    (let ((info (gptel-fsm-info fsm)))
      (when (macher-agent-plist-p info)
        (let ((tools (plist-get info :tools))
              (tool-results (plist-get info :tool-result))
              (updated nil))
          (when (and (listp tools) (cl-some (lambda (tl) (not (gptel-tool-p tl))) tools))
            (setq info (plist-put (copy-sequence info) :tools
                                  (cl-remove-if-not #'gptel-tool-p tools))
                  updated t))
          (when (and (listp tool-results)
                     (cl-some (lambda (tr) (not (gptel-tool-p (car-safe tr)))) tool-results))
            (unless updated (setq info (copy-sequence info)))
            (setq info (plist-put info :tool-result
                                  (macher-agent--sanitize-tool-result-entries tool-results info))
                  updated t))
          (when updated
            (macher-agent-set-fsm-info fsm info)
            (setf (gptel-fsm-info fsm) info)))))))

(defun macher-agent-install-tret-done-edge (fsm)
  "Ensure transition table for FSM routes `TRET' to `DONE' via unified arbiter."
  (when (and fsm (fboundp 'gptel-fsm-table))
    (let* ((orig-table (gptel-fsm-table fsm))
           (tret-cell (assq 'TRET orig-table)))
      (when tret-cell
        (let ((tret-edges (copy-alist (cdr tret-cell))))
          (unless (assq #'macher-agent--tret-should-stop-p tret-edges)
            (let* ((err-edge (cl-find-if (lambda (e) (eq (cdr e) 'ERRS)) tret-edges))
                   (rest-edges (if err-edge (remove err-edge tret-edges) tret-edges))
                   (new-edges (if err-edge
                                  (cons err-edge
                                        (cons (cons #'macher-agent--tret-should-stop-p 'DONE)
                                              rest-edges))
                                (cons (cons #'macher-agent--tret-should-stop-p 'DONE)
                                      rest-edges)))
                   (new-table (copy-alist orig-table)))
              (setf (alist-get 'TRET new-table) new-edges)
              (setf (gptel-fsm-table fsm) new-table))))))))

;;; FSM Callback Wrapping and Hijacking

(defun macher-agent-wrap-fsm-callback (actual-fsm target-buf orig-cb)
  "Build base wrapped FSM callback for ACTUAL-FSM, TARGET-BUF, and ORIG-CB.
Clears `macher-agent-active-fsm' on terminal states and sanitises nil tool
slots in `:tools' and `tool-result' entries."
  (lambda (&rest cb-args)
    (when (and target-buf
               (buffer-live-p target-buf)
               (fboundp 'gptel-fsm-state)
               (memq (gptel-fsm-state actual-fsm) '(DONE ERRS ABRT))
               (eq (buffer-local-value 'macher-agent-active-fsm target-buf)
                   actual-fsm))
      (with-current-buffer target-buf
        (setq-local macher-agent-active-fsm nil)))
    (let* ((first-arg (car cb-args))
           (cb-info (cadr cb-args)))
      (when (and (consp first-arg) (eq (car first-arg) 'tool-result))
        (let* ((raw-tr (cdr first-arg))
               (cb-tools (and (macher-agent-plist-p cb-info)
                              (plist-get cb-info :tools))))
          (when (and (listp cb-tools)
                     (cl-some (lambda (tl) (not (gptel-tool-p tl))) cb-tools))
            (setq cb-info (plist-put (copy-sequence cb-info) :tools
                                     (cl-remove-if-not #'gptel-tool-p cb-tools)))
            (setcar (cdr cb-args) cb-info))
          (when (and (listp raw-tr)
                     (cl-some (lambda (tr) (not (gptel-tool-p (car-safe tr)))) raw-tr))
            (setq raw-tr (macher-agent--sanitize-tool-result-entries raw-tr cb-info))
            (setcar cb-args (cons 'tool-result raw-tr)))))
      (apply orig-cb cb-args))))

(defun macher-agent-fsm-hijack-transform (arg1 &optional arg2)
  "Mutate the FSM using ARG1 and optional ARG2 to inject hooks and media."
  (let* ((callback (cond ((functionp arg1) arg1)
                         ((functionp arg2) arg2)
                         (t nil)))
         (actual-fsm (cond ((and (recordp arg1) (not (functionp arg1))) arg1)
                           ((and arg2 (recordp arg2) (not (functionp arg2))) arg2)
                           (t (macher-agent-get-active-fsm))))
         (info (when actual-fsm (gptel-fsm-info actual-fsm)))
         (orig-cb (when info (plist-get info :callback)))
         (target-buf (when info (plist-get info :buffer))))

    (when (and target-buf (buffer-live-p target-buf))
      (with-current-buffer target-buf
        (setq-local macher-agent-active-fsm actual-fsm)
        (setq-local macher-agent-turn-submission-delivered nil)
        (unless (and (macher-agent-plist-p info) (plist-get info :dry-run))
          (let ((u (macher-agent-unit-ensure target-buf)))
            (setf (macher-agent-unit-stop-reasons u) nil)
            (macher-agent-unit-set-state target-buf 'running))))
      (let* ((ctx (macher-agent-resolve-context target-buf))
             (inf (gptel-fsm-info actual-fsm)))
        (setq inf (plist-put inf :origin-buffer target-buf))
        (when (eq (bound-and-true-p gptel-use-tools) 'force)
          (setq inf (plist-put inf :use-tools 'force)))
        (when (macher-agent-valid-context-p ctx)
          (setf (macher-agent-context-owner-buffer ctx) target-buf)
          (setq inf (plist-put inf :macher-agent-context ctx)))

        (let ((prompt (plist-get inf :prompt)))
          (when (and prompt (stringp prompt))
            (let ((raw-prompt (replace-regexp-in-string "^[#>*[:space:]]+" "" (string-trim prompt))))
              (setq inf (plist-put inf :prompt raw-prompt))
              (when ctx (setf (macher-agent-context-prompt ctx) raw-prompt)))))

        (when (and target-buf (buffer-live-p target-buf))
          (macher-agent-cancel-scope-bind-fsm target-buf actual-fsm))
        (macher-agent-set-fsm-info actual-fsm inf)
        (setf (gptel-fsm-info actual-fsm) inf)))

    (when (and actual-fsm orig-cb (not (plist-get (gptel-fsm-info actual-fsm) :macher-agent-cb-wrapped)))
      (let* ((inf (gptel-fsm-info actual-fsm))
             (wrapped (macher-agent-wrap-fsm-callback actual-fsm target-buf orig-cb)))
        (setq inf (plist-put inf :callback wrapped))
        (setq inf (plist-put inf :macher-agent-cb-wrapped t))
        (macher-agent-set-fsm-info actual-fsm inf)
        (setf (gptel-fsm-info actual-fsm) inf)))

    (when actual-fsm
      (let* ((handlers (gptel-fsm-handlers actual-fsm))
             (all-states (delete-dups (append (mapcar #'car handlers) '(INIT WAIT TRET DONE ERRS ABRT))))
             (augmented-handlers
              (cl-loop for state in all-states
                       for funcs = (alist-get state handlers)
                       collect (cons state
                                     (cond
                                      ((eq state 'WAIT)
                                       (if (memq #'macher-agent--inject-media-fsm-logic funcs)
                                           funcs
                                         (cons #'macher-agent--inject-media-fsm-logic funcs)))
                                      ((eq state 'TRET)
                                       (if (memq #'macher-agent-sanitize-fsm-tool-results funcs)
                                           funcs
                                         (cons #'macher-agent-sanitize-fsm-tool-results funcs)))
                                      ((memq state '(DONE ERRS ABRT))
                                       (if (memq #'macher-agent-gptel-trigger-flush funcs)
                                           funcs
                                         (append funcs (list #'macher-agent-gptel-trigger-flush))))
                                      (t funcs))))))
        (macher-agent-set-fsm-handlers actual-fsm augmented-handlers)
        (setf (gptel-fsm-handlers actual-fsm) augmented-handlers))
      (macher-agent-install-tret-done-edge actual-fsm)
      (run-hook-with-args 'macher-agent-fsm-hijack-hook actual-fsm target-buf))

    (when callback (funcall callback))
    (when actual-fsm
      (run-hook-with-args 'macher-agent-post-prompt-transform-hook actual-fsm))))

(defconst macher-agent--flv-override-vars
  '(gptel-system-prompt gptel-model gptel-temperature
                        gptel-max-tokens gptel--num-messages-to-send)
  "Buffer-local `gptel' variables whose file-local overrides take precedence.")

(defun macher-agent--flv-overrides ()
  "Return file-local `(VAR . VAL)' cells overriding preset defaults."
  (let ((flv (bound-and-true-p file-local-variables-alist)))
    (cl-loop for var in macher-agent--flv-override-vars
             for cell = (assq var flv)
             when cell collect cell)))

(defconst macher-agent--bounds-comment-prefix "<!-- macher-agent-gptel-bounds: "
  "Prefix of the standalone HTML comment storing oversized `gptel--bounds'.")

(defconst macher-agent--local-vars-max-bytes 2000
  "Threshold in bytes above which `gptel--bounds' is moved out of Local Variables.
Kept comfortably below GNU Emacs's 3,000-byte footer scan window.")

(defconst macher-agent--recoverable-local-vars
  `((gptel--preset . symbolp)
    (gptel-model . ,(lambda (v) (or (symbolp v) (stringp v))))
    (gptel--backend-name . stringp)
    (gptel-system-prompt . ,(lambda (v) (or (stringp v) (symbolp v) (listp v))))
    (gptel--tool-names . listp)
    (gptel-temperature . ,(lambda (v) (or (null v) (numberp v))))
    (gptel-max-tokens . ,(lambda (v) (or (null v) (integerp v))))
    (gptel--num-messages-to-send . ,(lambda (v) (or (null v) (integerp v))))
    (gptel--bounds . listp))
  "Safe whitelist of `gptel' local variables eligible for legacy footer recovery.")

(defun macher-agent--find-trailing-html-local-var-blocks ()
  "Scan backwards from EOF for contiguous HTML `Local Variables:' footer blocks.
Also detects an immediately preceding `macher-agent-gptel-bounds' comment.
Returns a plist describing `:start', `:end', `:blocks', `:ext-bounds-beg',
`:ext-bounds-end', and `:ext-bounds-raw', or nil when no footer exists."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-max))
      (skip-chars-backward " \t\r\n")
      (let ((footer-end (point))
            (blocks nil)
            (ext-beg nil)
            (ext-end nil)
            (ext-raw nil)
            (keep-scanning t))
        (while (and keep-scanning (> (point) (point-min)))
          (let ((line-beg (line-beginning-position))
                (line-end (line-end-position)))
            (cond
             ((save-excursion
                (goto-char line-beg)
                (looking-at "[ \t]*<!--+[ \t]*End:[ \t]*--+>[ \t]*$"))
              (let ((block-end line-end))
                (goto-char line-beg)
                (if (re-search-backward
                     "^[ \t]*<!--+[ \t]*Local Variables:[ \t]*--+>[ \t]*$"
                     (max (point-min) (- block-end 262144)) t)
                    (let* ((block-beg (match-beginning 0))
                           (body-beg (save-excursion
                                       (goto-char (match-end 0))
                                       (forward-line 1)
                                       (point)))
                           (raw-lines
                            (when (< body-beg line-beg)
                              (split-string
                               (buffer-substring-no-properties body-beg line-beg)
                               "\n" t))))
                      (push (list block-beg block-end raw-lines) blocks)
                      (goto-char block-beg)
                      (skip-chars-backward " \t\r\n"))
                  (setq keep-scanning nil))))
             ((save-excursion
                (goto-char line-beg)
                (looking-at "[ \t]*<!--+[ \t]*macher-agent-gptel-bounds:[ \t]*\\(.*?\\)[ \t]*--+>[ \t]*$"))
              (unless ext-raw
                (setq ext-beg line-beg
                      ext-end line-end
                      ext-raw (match-string-no-properties 1)))
              (goto-char line-beg)
              (skip-chars-backward " \t\r\n"))
             (t
              (setq keep-scanning nil)))))
        (when (or blocks ext-raw)
          (let ((start-pos (apply #'min
                                  (delq nil
                                        (append (when ext-beg (list ext-beg))
                                                (mapcar #'car blocks))))))
            (list :start start-pos
                  :end footer-end
                  :blocks blocks
                  :ext-bounds-beg ext-beg
                  :ext-bounds-end ext-end
                  :ext-bounds-raw ext-raw)))))))

(defun macher-agent--parse-html-local-var-line (line)
  "Parse an HTML comment local-variable LINE into `(VAR . RAW-VALUE)' or nil."
  (when (and (stringp line)
             (string-match
              "\\`[ \t]*<!--+[ \t]*\\([^: \t]+\\):[ \t]*\\(.*?\\)[ \t]*--+>[ \t]*\\'"
              line))
    (cons (intern (match-string 1 line))
          (string-trim (match-string 2 line)))))

(defun macher-agent--safe-read-local-var-value (var raw-val)
  "Safely parse RAW-VAL for whitelisted VAR without evaluating code.
Returns `(t . VALUE)' when VAR is whitelisted and parsed VALUE passes its
type predicate, or nil otherwise."
  (when-let* ((pred (alist-get var macher-agent--recoverable-local-vars))
              ((stringp raw-val))
              ((not (string-empty-p raw-val))))
    (condition-case nil
        (let* ((parsed (read-from-string raw-val))
               (val (car parsed)))
          (when (funcall pred val)
            (cons t val)))
      (error nil))))

(defun macher-agent--clear-local-variables-gptel-props ()
  "Remove `gptel' properties from trailing HTML local-variables footer."
  (when-let* ((info (macher-agent--find-trailing-html-local-var-blocks))
              (start (plist-get info :start)))
    (with-silent-modifications
      (remove-text-properties start (point-max)
                              '(gptel nil front-sticky nil)))))

(defun macher-agent-prepare-local-vars-before-save ()
  "Coalesce split or oversized HTML `Local Variables:' blocks before saving.
Runs on `gptel-save-state-hook' so `gptel--save-state' sees a single
compact footer within Emacs's 3,000-byte window."
  (when (and (bound-and-true-p gptel-mode)
             (not (derived-mode-p 'org-mode)))
    (when-let* ((info (macher-agent--find-trailing-html-local-var-blocks)))
      (let* ((blocks (plist-get info :blocks))
             (ext-raw (plist-get info :ext-bounds-raw))
             (first-beg (car (car blocks)))
             (needs-compact
              (or (> (length blocks) 1)
                  ext-raw
                  (and first-beg
                       (> (- (point-max) first-beg)
                          macher-agent--local-vars-max-bytes)))))
        (when needs-compact
          (let ((order nil)
                (vals (make-hash-table :test #'eq)))
            (dolist (blk blocks)
              (dolist (line (nth 2 blk))
                (when-let* ((parsed (macher-agent--parse-html-local-var-line line))
                            (var (car parsed)))
                  (unless (eq var 'gptel--bounds)
                    (unless (gethash var vals)
                      (push var order))
                    (puthash var (cdr parsed) vals)))))
            (save-excursion
              (save-restriction
                (widen)
                (let ((start (plist-get info :start))
                      (end (point-max)))
                  (delete-region start end)
                  (goto-char start)
                  (insert "<!-- Local Variables: -->\n")
                  (dolist (var (nreverse order))
                    (insert (format "<!-- %s: %s -->\n" var (gethash var vals))))
                  (insert "<!-- End: -->\n"))))))))))

(defun macher-agent-externalize-oversized-gptel-bounds ()
  "Move oversized `gptel--bounds' out of `Local Variables:' into a comment.
Runs on `before-save-hook' after `gptel--save-state' and before
`macher-agent-persist-missing-preset-tools' so the Emacs `Local Variables:'
block remains well under Emacs's 3,000-byte scan limit."
  (when (and (bound-and-true-p gptel-mode)
             (not (derived-mode-p 'org-mode)))
    (when-let* ((info (macher-agent--find-trailing-html-local-var-blocks))
                (blocks (plist-get info :blocks)))
      (let* ((first-beg (car (car blocks)))
             (too-large (or (> (length blocks) 1)
                            (and first-beg
                                 (> (- (point-max) first-beg)
                                    macher-agent--local-vars-max-bytes)))))
        (when too-large
          (let ((order nil)
                (vals (make-hash-table :test #'eq))
                (bounds-raw (plist-get info :ext-bounds-raw)))
            (dolist (blk blocks)
              (dolist (line (nth 2 blk))
                (when-let* ((parsed (macher-agent--parse-html-local-var-line line))
                            (var (car parsed)))
                  (if (eq var 'gptel--bounds)
                      (setq bounds-raw (cdr parsed))
                    (unless (gethash var vals)
                      (push var order))
                    (puthash var (cdr parsed) vals)))))
            (when bounds-raw
              (save-excursion
                (save-restriction
                  (widen)
                  (let ((start (plist-get info :start))
                        (end (point-max)))
                    (delete-region start end)
                    (goto-char start)
                    (insert (format "%s%s -->\n"
                                    macher-agent--bounds-comment-prefix
                                    bounds-raw))
                    (insert "<!-- Local Variables: -->\n")
                    (dolist (var (nreverse order))
                      (insert (format "<!-- %s: %s -->\n" var (gethash var vals))))
                    (insert "<!-- End: -->\n"))))
              (macher-agent--clear-local-variables-gptel-props))))))))

(defun macher-agent--recover-trailing-gptel-state ()
  "Recover externalised `gptel--bounds' and legacy oversized `Local Variables:'.
Runs before standard `hack-local-variables-hook' handlers so `gptel-model'
and related variables are already bound locally when mode switches run."
  (when (and (buffer-file-name)
             (not (derived-mode-p 'org-mode)))
    (when-let* ((info (macher-agent--find-trailing-html-local-var-blocks)))
      (let* ((blocks (plist-get info :blocks))
             (ext-raw (plist-get info :ext-bounds-raw))
             (first-beg (car (car blocks)))
             (legacy-oversized
              (or (> (length blocks) 1)
                  (and first-beg
                       (> (- (point-max) first-beg) 2500)))))
        (when (and ext-raw (not (local-variable-p 'gptel--bounds)))
          (when-let* ((res (macher-agent--safe-read-local-var-value
                            'gptel--bounds ext-raw)))
            (setq-local gptel--bounds (cdr res))))
        (when legacy-oversized
          (let ((recovered (make-hash-table :test #'eq)))
            (dolist (blk blocks)
              (dolist (line (nth 2 blk))
                (when-let* ((parsed (macher-agent--parse-html-local-var-line line))
                            (var (car parsed))
                            (res (macher-agent--safe-read-local-var-value
                                  var (cdr parsed))))
                  (puthash var (cdr res) recovered))))
            (maphash
             (lambda (var val)
               (unless (or (assq var file-local-variables-alist)
                           (local-variable-p var))
                 (set (make-local-variable var) val)
                 (push (cons var val) file-local-variables-alist)))
             recovered)))))))

(defun macher-agent--sanitize-bounds (bounds)
  "Return a copy of BOUNDS keeping only valid in-range entries."
  (when (and (listp bounds) (consp bounds))
    (let ((pmin (point-min))
          (pmax (point-max)))
      (if (symbolp (caar bounds))
          (cl-loop for group in bounds
                   for prop = (car group)
                   for valid = (cl-loop for entry in (cdr group)
                                        when (and (consp entry)
                                                  (integerp (car entry))
                                                  (integerp (cadr entry))
                                                  (>= (car entry) pmin)
                                                  (< (car entry) (cadr entry))
                                                  (<= (cadr entry) pmax))
                                        collect entry)
                   when valid collect (cons prop valid))
        (cl-loop for entry in bounds
                 when (and (consp entry)
                           (integerp (car entry))
                           (integerp (cdr entry))
                           (>= (car entry) pmin)
                           (< (car entry) (cdr entry))
                           (<= (cdr entry) pmax))
                 collect entry)))))

(defun macher-agent--bounds-need-restore-p ()
  "Return non-nil when `gptel--bounds' has unapplied text properties."
  (when-let* ((bounds (bound-and-true-p gptel--bounds))
              (safe-bounds (macher-agent--sanitize-bounds bounds)))
    (let ((missing nil))
      (if (symbolp (caar safe-bounds))
          (dolist (group safe-bounds)
            (let ((prop (car group)))
              (dolist (entry (cdr group))
                (when (and (not missing)
                           (not (if (eq prop 'response)
                                    (eq (get-text-property (car entry) 'gptel) 'response)
                                  (get-text-property (car entry) 'gptel))))
                  (setq missing t)))))
        (dolist (entry safe-bounds)
          (when (and (not missing)
                     (not (get-text-property (car entry) 'gptel)))
            (setq missing t))))
      missing)))

(defun macher-agent--restore-bounds-props ()
  "Apply `gptel' text properties from `gptel--bounds' for in-range entries."
  (when-let* ((bounds (bound-and-true-p gptel--bounds))
              (safe-bounds (macher-agent--sanitize-bounds bounds)))
    (if (fboundp 'gptel--restore-props)
        (gptel--restore-props safe-bounds)
      (with-silent-modifications
        (if (symbolp (caar safe-bounds))
            (dolist (group safe-bounds)
              (let ((prop (car group)))
                (dolist (entry (cdr group))
                  (add-text-properties
                   (car entry) (cadr entry)
                   (if (eq prop 'response)
                       '(gptel response front-sticky (gptel) rear-nonsticky (gptel))
                     (list 'gptel (if (> (length entry) 2)
                                      (cons prop (nth 2 entry))
                                    prop)
                           'rear-nonsticky '(gptel)))))))
          (dolist (entry safe-bounds)
            (add-text-properties
             (car entry) (cdr entry)
             '(gptel response front-sticky (gptel) rear-nonsticky (gptel)))))))
    (macher-agent--clear-local-variables-gptel-props)))

(defun macher-agent--restore-saved-gptel-state ()
  "Restore saved gptel preset, tools, and bounds.
Preserves any file-local variable overrides."
  (when (and (buffer-file-name) (fboundp 'gptel--restore-state))
    (let* ((saved-overrides (macher-agent--flv-overrides))
           (preset-sym (bound-and-true-p gptel--preset))
           (preset-spec (when preset-sym
                          (macher-agent-lookup-skill-spec preset-sym nil (current-buffer)))))
      (when (and preset-spec (plist-get preset-spec :is-command))
        (setq-local gptel--preset nil))
      (ignore-errors (gptel--restore-state))
      (when (macher-agent--bounds-need-restore-p)
        (macher-agent--restore-bounds-props))
      (macher-agent--clear-local-variables-gptel-props)
      (dolist (cell saved-overrides)
        (set (make-local-variable (car cell)) (cdr cell))))))

(defun macher-agent-reconcile-restored-buffer (&optional force-restore)
  "Reconcile saved `gptel' session metadata in current buffer idempotently.
When FORCE-RESTORE is non-nil, run `macher-agent--restore-saved-gptel-state'
unconditionally; otherwise run it only when buffer state diverges."
  (when (buffer-file-name)
    (macher-agent--recover-trailing-gptel-state)
    (macher-agent--clear-local-variables-gptel-props))
  (let* ((was-restored (bound-and-true-p macher-agent--is-restored-session))
         (preset-diverged (macher-agent--needs-preset-reconcile-p))
         (bounds-missing (macher-agent--bounds-need-restore-p))
         (needs-reconcile (or force-restore preset-diverged bounds-missing)))
    (when (or was-restored needs-reconcile)
      (setq-local macher-agent-presets nil)
      (setq-local macher-agent--is-restored-session nil)
      (cond
       ((or force-restore preset-diverged)
        (macher-agent--restore-saved-gptel-state))
       (bounds-missing
        (macher-agent--restore-bounds-props)))
      (macher-agent--clear-local-variables-gptel-props)
      (macher-agent-sync-preset-before-save)
      (when (fboundp 'gptel--update-header-line)
        (gptel--update-header-line)))))

(defun macher-agent-restore-local-state ()
  "Restore agent variables natively after Emacs parses file-local variables."
  (macher-agent--recover-trailing-gptel-state)
  (when (or (local-variable-p 'gptel--preset)
            (local-variable-p 'gptel--bounds)
            (local-variable-p 'gptel-model)
            (local-variable-p 'gptel-backend)
            (local-variable-p 'gptel--backend-name)
            (local-variable-p 'gptel--tool-names))
    (let ((current-root (macher-agent-root default-directory)))
      (when current-root
        (macher-agent-init-workspace-state current-root)))
    (macher-agent-reconcile-restored-buffer t)
    (setq-local macher-agent--is-restored-session t)))

(defun macher-agent-get-context-window-tokens (&optional buf model-override)
  "Return context window in tokens for MODEL-OVERRIDE or BUF's `gptel-model'.
Reads the `:context-window' property (in thousands of tokens) from the
resolved model symbol, returning an integer token count or nil if unset."
  (let* ((target-buf (or (and (bufferp buf) (buffer-live-p buf) buf)
                         (current-buffer)))
         (model (or model-override
                    (when (buffer-live-p target-buf)
                      (buffer-local-value 'gptel-model target-buf))))
         (model-sym (cond
                     ((symbolp model) model)
                     ((stringp model) (intern-soft model))
                     (t nil)))
         (ctx-win (and model-sym (get model-sym :context-window))))
    (when (and (numberp ctx-win) (> ctx-win 0))
      (max 1 (round (* ctx-win 1000.0))))))

(defun macher-agent-get-context-window-chars (&optional buf model-override)
  "Return derived snip character budget for MODEL-OVERRIDE or BUF.
Converts `macher-agent-get-context-window-tokens' via
`macher-agent-chars-per-token', falling back to
`macher-agent-default-snip-chars' when `:context-window' is unset."
  (if-let* ((tokens (macher-agent-get-context-window-tokens buf model-override)))
      (* tokens macher-agent-chars-per-token)
    macher-agent-default-snip-chars))

;;; Prompt Transformation and Inline Skill Extraction

(defun macher-agent--last-prompt-prefix-pos (limit &optional orig-buf)
  "Return trailing prompt-heading position before LIMIT for unpropertied chats.
Matches lines beginning with `gptel-prompt-prefix-string' (outside fenced code
blocks) only when preceded by a reasoning/tool fence or starting with a
registered `:is-command' tag in ORIG-BUF."
  (save-excursion
    (let* ((raw-pfx (when (fboundp 'gptel-prompt-prefix-string)
                      (ignore-errors (gptel-prompt-prefix-string))))
           (pfx (and (stringp raw-pfx)
                     (replace-regexp-in-string "\\`[ \t\r\n]+" "" raw-pfx)))
           (heading-re (if (and pfx (not (string-empty-p pfx)))
                           (concat "^" (regexp-quote pfx))
                         "^\\(?:###\\|\\*\\*\\*\\)[ \t]+"))
           (lookup-buf (if (and orig-buf (buffer-live-p orig-buf))
                           orig-buf
                         (current-buffer)))
           (seen-prior-block nil)
           (last-pos nil)
           (last-had-block nil)
           (last-is-cmd nil))
      (goto-char (point-min))
      (while (< (point) limit)
        (cond
         ((looking-at "^[ \t]*```[ \t]*\\(reasoning\\|tool\\)\\b")
          (setq seen-prior-block t)
          (forward-line 1)
          (unless (re-search-forward "^[ \t]*```[ \t]*$" limit 'move)
            (goto-char limit)))
         ((looking-at "^[ \t]*```")
          (forward-line 1)
          (unless (re-search-forward "^[ \t]*```[ \t]*$" limit 'move)
            (goto-char limit)))
         ((let ((case-fold-search t))
            (looking-at "^[ \t]*#\\+begin_\\(src\\|example\\|tool\\)\\b"))
          (let ((end-re (format "^[ \t]*#\\+end_%s\\b" (match-string 1)))
                (case-fold-search t))
            (when (string-equal (downcase (match-string 1)) "tool")
              (setq seen-prior-block t))
            (forward-line 1)
            (unless (re-search-forward end-re limit 'move)
              (goto-char limit))))
         ((looking-at heading-re)
          (let* ((hpos (point))
                 (after-pfx (match-end 0))
                 (cmd-p
                  (save-excursion
                    (goto-char after-pfx)
                    (skip-chars-forward " \t")
                    (when (looking-at "@\\([[:alnum:]_-]+\\)")
                      (let ((sym (intern (match-string-no-properties 1))))
                        (with-current-buffer lookup-buf
                          (let ((spec (macher-agent-lookup-skill-spec sym nil lookup-buf)))
                            (and spec (plist-get spec :is-command)))))))))
            (setq last-pos hpos
                  last-had-block seen-prior-block
                  last-is-cmd cmd-p))
          (forward-line 1))
         (t
          (forward-line 1))))
      (when (and last-pos
                 (> last-pos (point-min))
                 (or last-had-block last-is-cmd))
        last-pos))))

(defun macher-agent-prompt-start-pos (&optional end-pos orig-buf)
  "Return start position of the trailing user prompt before END-POS.
ORIG-BUF is optionally used when resolving command prefixes in fallback mode."
  (save-excursion
    (let ((limit (or end-pos (point-max))))
      (goto-char limit)
      (skip-chars-backward " \t\r\n")
      (while (and (> (point) (point-min))
                  (eq (get-text-property (1- (point)) 'gptel) 'ignore))
        (goto-char (or (previous-single-property-change (point) 'gptel)
                       (point-min)))
        (skip-chars-backward " \t\r\n"))
      (let* ((prop-start
              (if (and (> (point) (point-min))
                       (get-text-property (1- (point)) 'gptel))
                  (point)
                (or (previous-single-property-change (point) 'gptel)
                    (point-min))))
             (wire-end (when (functionp macher-agent-last-committed-pos-function)
                         (funcall macher-agent-last-committed-pos-function
                                  (current-buffer) limit)))
             (best (if (and wire-end (> wire-end prop-start))
                       wire-end
                     prop-start)))
        (if (and (= best (point-min)) (null wire-end))
            (or (macher-agent--last-prompt-prefix-pos limit orig-buf)
                best)
          best)))))

(defun macher-agent--skip-prompt-prefix (pos)
  "Advance from POS past whitespace and prompt prefix (`### ', `*** ')."
  (save-excursion
    (goto-char pos)
    (skip-chars-forward " \t\r\n")
    (let ((pfx (when (fboundp 'gptel-prompt-prefix-string)
                 (ignore-errors (gptel-prompt-prefix-string)))))
      (cond
       ((and (stringp pfx)
             (not (string-empty-p pfx))
             (looking-at (regexp-quote pfx)))
        (goto-char (match-end 0)))
       ((looking-at "\\(?:#+\\|\\*+\\|>+\\)[ \t]+")
        (goto-char (match-end 0)))))
    (skip-chars-forward " \t")
    (point)))

(defun macher-agent-extract-inline-skills (prompt-start orig-buf)
  "Extract inline skill tags from PROMPT-START using ORIG-BUF context."
  (let ((matched-skills nil)
        (inline-preset-used nil)
        (known (when (and (bufferp orig-buf) (buffer-live-p orig-buf))
                 (with-current-buffer orig-buf (bound-and-true-p gptel--known-presets))))
        (first-non-ws (macher-agent--skip-prompt-prefix prompt-start))
        (stop nil))
    (save-excursion
      (goto-char prompt-start)
      (while (and (not stop) (< (point) (point-max)))
        (cond
         ((looking-at "^[ \t]*```")
          (let ((after-open (save-excursion (forward-line 1) (point))))
            (goto-char after-open)
            (if (re-search-forward "^[ \t]*```[ \t]*$" nil t)
                (forward-line 1)
              (goto-char after-open))))
         ((let ((case-fold-search t))
            (looking-at "^[ \t]*#\\+begin_\\(src\\|example\\|tool\\|reasoning\\)\\b"))
          (let ((end-re (format "^[ \t]*#\\+end_%s\\b" (match-string 1)))
                (case-fold-search t)
                (after-open (save-excursion (forward-line 1) (point))))
            (goto-char after-open)
            (if (re-search-forward end-re nil t)
                (forward-line 1)
              (goto-char after-open))))
         ((re-search-forward "@\\([[:alnum:]_-]+\\)" (line-end-position) t)
          (when (and (not (eq (get-text-property (match-beginning 0) 'gptel) 'response))
                     (not (get-text-property (match-beginning 0) 'macher-agent-aborted))
                     (or (= (match-beginning 0) (point-min))
                         (memq (char-before (match-beginning 0)) '(32 ?\t ?\n ?\r 62))))
            (let* ((match-start (match-beginning 0))
                   (sym-name (match-string-no-properties 1))
                   (sym (intern sym-name))
                   (skill-spec (when (and (bufferp orig-buf) (buffer-live-p orig-buf))
                                 (with-current-buffer orig-buf
                                   (macher-agent-lookup-skill-spec sym nil orig-buf))))
                   (sym-is-cmd (and skill-spec (plist-get skill-spec :is-command)))
                   (is-cmd (and sym-is-cmd (= match-start first-non-ws)))
                   (is-valid
                    (if sym-is-cmd
                        is-cmd
                      (when (and (bufferp orig-buf) (buffer-live-p orig-buf))
                        (with-current-buffer orig-buf
                        (or (assoc sym known)
                            (and (fboundp 'gptel-get-preset)
                                 (ignore-errors (gptel-get-preset sym)))
                            (when (bound-and-true-p macher-agent-global-skills-alist)
                              (assoc sym macher-agent-global-skills-alist))
                            (when-let* ((ctx (macher-agent-resolve-context orig-buf)))
                              (when (fboundp 'macher-agent-workspace-skills-alist)
                                (ignore-errors (assoc sym (macher-agent-workspace-skills-alist ctx)))))
                            (when (fboundp 'gptel-get-tool)
                              (or (ignore-errors (gptel-get-tool sym-name))
                                  (ignore-errors (gptel-get-tool (replace-regexp-in-string "-" "_" sym-name)))
                                  (ignore-errors (gptel-get-tool (replace-regexp-in-string "_" "-" sym-name)))))))))))
              (when is-valid
                (setq inline-preset-used t)
                (push sym matched-skills)
                (replace-match "")
                (when (looking-at "[ \t]+")
                  (replace-match ""))
                (when is-cmd
                  (setq stop t))))))
         (t
          (forward-line 1)))))
    (cons (nreverse matched-skills) inline-preset-used)))

(defun macher-agent--update-fsm-info-from-transmission-state (fsm state)
  "Update FSM info plist and encoded request data from transmission STATE."
  (when (and fsm state)
    (let* ((old-info (gptel-fsm-info fsm))
           (prev-backend (when (macher-agent-plist-p old-info)
                           (plist-get old-info :backend)))
           (new-info (copy-sequence old-info))
           (compiled (macher-agent-transmission-state-compiled-prompt state))
           (model (macher-agent-transmission-state-model state))
           (backend (macher-agent-transmission-state-backend state))
           (tools (macher-agent-transmission-state-tools state)))
      (setq new-info (plist-put new-info :system compiled))
      (when backend
        (setq new-info (plist-put new-info :backend backend)))
      (setq new-info (plist-put new-info :model model))
      (setq new-info (plist-put new-info :temperature (macher-agent-transmission-state-temperature state)))
      (setq new-info (plist-put new-info :max-tokens (macher-agent-transmission-state-max-tokens state)))
      (setq new-info (plist-put new-info :request-params (macher-agent-transmission-state-request-params state)))
      (setq new-info (plist-put new-info :disable-local-tools (macher-agent-transmission-state-disable-local-tools state)))
      (setq new-info (plist-put new-info :tools tools))
      (macher-agent-set-fsm-info fsm new-info)
      (macher-agent--sync-fsm-request-data
       fsm compiled tools model backend prev-backend))))

(defun macher-agent-transformer-deduplicate-tools (async-fn fsm)
  "Remove redundant tool usage blocks for FSM and invoke ASYNC-FN."
  (when (and macher-agent-max-duplicate-tools
             (> macher-agent-max-duplicate-tools 0))
    (let ((seen-tools (make-hash-table :test 'equal)))
      (save-excursion
        (goto-char (point-max))
        (while (re-search-backward "^[ \t]*\\(```\\|#\\+begin_src \\)tool\\(.*\\)$" nil t)
          (let* ((start (match-beginning 0))
                 (signature (save-match-data (string-trim (match-string 2))))
                 (is-markdown (string= (match-string 1) "```"))
                 (end-regex (if is-markdown "^[ \t]*```$" "^[ \t]*#\\+end_src$"))
                 (count (gethash signature seen-tools 0)))
            (when (or (get-text-property (match-beginning 1) 'gptel)
                      (get-text-property (match-beginning 1) 'gptel-tool)
                      (get-text-property (match-beginning 1) 'gptel-response)
                      (get-text-property (match-beginning 1) 'gptel-prompt)
                      (get-text-property start 'gptel)
                      (get-text-property start 'gptel-tool)
                      (get-text-property start 'gptel-response)
                      (get-text-property start 'gptel-prompt))
              (save-excursion
                (goto-char start)
                (when (re-search-forward end-regex nil t)
                  (let* ((content-start (save-excursion
                                          (goto-char start)
                                          (forward-line 1)
                                          (point)))
                         (content-end (match-beginning 0)))
                    (if (>= count macher-agent-max-duplicate-tools)
                        (when (< content-start content-end)
                          (delete-region content-start content-end)
                          (goto-char content-start)
                          (insert "{\"status\": \"omitted\", \"reason\": \"duplicate\"}\n"))
                      (puthash signature (1+ count) seen-tools)))))))))))
  (when-let* ((fn async-fn)
              ((functionp fn)))
    (funcall fn))
  (when fsm
    (run-hook-with-args 'macher-agent-post-prompt-transform-hook fsm)))

(defun macher-agent--transformer-sync-context (orig-buf context)
  "Synchronise CONTEXT struct to live ORIG-BUF."
  (cl-check-type orig-buf buffer)
  (cl-check-type context macher-agent-context)
  (when (buffer-live-p orig-buf)
    (macher-agent-inject-context-state context (buffer-local-value 'gptel-directives orig-buf))
    (run-hook-with-args 'macher-agent-context-sync-hook context))
  (let* ((active-fsm (macher-agent-get-active-fsm))
         (info-prompt (when active-fsm
                        (ignore-errors (plist-get (gptel-fsm-info active-fsm) :prompt)))))
    (when (and info-prompt (not (string-empty-p (string-trim info-prompt))))
      (setf (macher-agent-context-prompt context) info-prompt)))
  context)

(defun macher-agent--transformer-resolve-skills (buffer-presets inline-skills known &optional context target-buf)
  "Resolve transmission skills from BUFFER-PRESETS and INLINE-SKILLS.
Uses KNOWN presets, optional CONTEXT, and TARGET-BUF."
  (let ((combined (delete-dups (append buffer-presets inline-skills nil)))
        (ctx (or (and (macher-agent-valid-context-p context) context)
                 (macher-agent-resolve-context target-buf)))
        (acc nil)
        (exclusive-found nil))
    (dolist (p combined (nreverse acc))
      (let* ((spec (when (symbolp p)
                     (macher-agent-lookup-skill-spec p ctx target-buf known t)))
             (excl (plist-get spec :exclusive)))
        (if excl
            (progn
              (setq acc (list p))
              (setq exclusive-found t))
          (unless exclusive-found
            (push p acc)))))))

(defun macher-agent--transformer-detect-redirect (inline-preset-used inline-skills known ctx)
  "Detect whether INLINE-PRESET-USED triggers a command redirect.
Inspects INLINE-SKILLS against KNOWN presets and CTX."
  (when-let* ((_ inline-preset-used)
              (skill (car inline-skills)))
    (let* ((spec (when (symbolp skill)
                   (macher-agent-lookup-skill-spec skill ctx nil known t)))
           (is-command (or (and (listp skill) (plist-get skill :is-command))
                           (and spec (plist-get spec :is-command)))))
      (when is-command
        skill))))

(defun macher-agent-transmission-install ()
  "Register core transmission pipeline steps in strict execution order."
  (setq macher-agent-active-fsm-function #'macher-agent-get-active-fsm)
  (setq macher-agent-fsm-info-function #'gptel-fsm-info)
  (setq macher-agent-mid-turn-recompile-function #'macher-agent-recompile-and-sync-buffer-turn)
  (macher-agent-register-pipeline-step 'transmission #'macher-agent-pipe--hydrate-base-state 10)
  (macher-agent-register-pipeline-step 'transmission #'macher-agent-pipe--apply-skills-and-presets 20)
  (macher-agent-register-pipeline-step 'transmission #'macher-agent-pipe--extract-redirect 30)
  (macher-agent-register-pipeline-step 'transmission #'macher-agent-pipe--inject-dynamic-context-tools 40)
  (macher-agent-register-pipeline-step 'transmission #'macher-agent-pipe--process-hidden-blocks 50)
  (macher-agent-register-pipeline-step 'transmission #'macher-agent-pipe--auto-retain-use-skill 53)
  (macher-agent-register-pipeline-step 'transmission #'macher-agent-pipe--auto-enable-task-tool 54)
  (macher-agent-register-pipeline-step 'transmission #'macher-agent-pipe--append-boot-directive 70)
  (macher-agent-register-pipeline-step 'transmission #'macher-agent-pipe--inject-skill-directive 87)
  (macher-agent-register-pipeline-step 'transmission #'macher-agent-pipe--init-core-directives 95)
  (macher-agent-register-pipeline-step 'transmission #'macher-agent-pipe--compile-directives 100))

(defun macher-agent--merge-tools (tools1 tools2)
  "Merge TOOLS1 and TOOLS2, deduplicating by canonical tool name."
  (let ((seen (make-hash-table :test 'equal))
        (merged nil))
    (dolist (tool (append tools1 tools2))
      (when tool
        (let* ((name (macher-agent-canonical-tool-name tool))
               (key (if (stringp name)
                        (downcase (replace-regexp-in-string "-" "_" name))
                      name)))
          (unless (gethash key seen)
            (puthash key t seen)
            (push tool merged)))))
    (nreverse merged)))

(defun macher-agent--refresh-tool-struct (tool context)
  "Return refreshed `gptel-tool' struct for TOOL in CONTEXT when resolvable."
  (if (macher-agent-tool-valid-p tool)
      (let* ((cname (macher-agent-canonical-tool-name tool))
             (resolved (when cname
                         (ignore-errors
                           (macher-agent-resolve-tool cname nil nil context)))))
        (if (macher-agent-tool-valid-p resolved)
            resolved
          tool))
    tool))

(defun macher-agent--ensure-tool-in-list (tools tool-name &optional ctx target-buf fallback-var)
  "Return TOOLS with TOOL-NAME appended when not already present.
Resolves TOOL-NAME via CTX, TARGET-BUF `gptel-get-tool', or FALLBACK-VAR."
  (if (cl-some (lambda (tl)
                 (equal (macher-agent-canonical-tool-name tl) tool-name))
               tools)
      tools
    (let* ((resolved (ignore-errors (macher-agent-resolve-tool tool-name nil nil ctx)))
           (tool (or (and (macher-agent-tool-valid-p resolved) resolved)
                     (and (fboundp 'gptel-get-tool)
                          (if (and (bufferp target-buf) (buffer-live-p target-buf))
                              (with-current-buffer target-buf
                                (ignore-errors (gptel-get-tool tool-name)))
                            (ignore-errors (gptel-get-tool tool-name))))
                     (and fallback-var (boundp fallback-var) (symbol-value fallback-var)))))
      (if (macher-agent-tool-valid-p tool)
          (append tools (list tool))
        tools))))

(defun macher-agent--stale-server-tool-request-params-p (request-params &optional context target-buf)
  "Return non-nil when REQUEST-PARAMS matches a `:disable-local-tools' skill.
Inspects CONTEXT and TARGET-BUF preset and skill registries."
  (when request-params
    (let* ((buf (or (and (bufferp target-buf) (buffer-live-p target-buf) target-buf)
                    (current-buffer)))
           (ctx (or (and (macher-agent-valid-context-p context) context)
                    (macher-agent-resolve-context buf)))
           (known (if (local-variable-p 'gptel--known-presets buf)
                      (buffer-local-value 'gptel--known-presets buf)
                    (bound-and-true-p gptel--known-presets)))
           (ws-skills (when (macher-agent-valid-context-p ctx)
                        (ignore-errors (macher-agent-workspace-skills-alist ctx))))
           (global-skills (bound-and-true-p macher-agent-global-skills-alist)))
      (cl-some
       (lambda (entry)
         (let* ((sym (car-safe entry))
                (raw-spec (cdr-safe entry))
                (spec (if (and (symbolp sym) (listp raw-spec))
                          (macher-agent-merge-preset-meta sym raw-spec)
                        raw-spec)))
           (and (listp spec)
                (plist-get spec :disable-local-tools)
                (equal request-params (plist-get spec :request-params)))))
       (append known ws-skills global-skills)))))

(defun macher-agent--reconcile-diverged-presets (orig-buf &optional context)
  "Clear stale `macher-agent-presets' on ORIG-BUF when `gptel--preset' diverges.
Returns the effective `macher-agent-presets' list for ORIG-BUF in CONTEXT."
  (when (and (bufferp orig-buf) (buffer-live-p orig-buf))
    (with-current-buffer orig-buf
      (let* ((buffer-presets (bound-and-true-p macher-agent-presets))
             (buf-gptel-preset (macher-agent-normalise-preset-name (bound-and-true-p gptel--preset)))
             (primary (when buffer-presets
                        (macher-agent-primary-preset-symbol buffer-presets context orig-buf))))
        (if (and buffer-presets buf-gptel-preset (not (eq buf-gptel-preset primary)))
            (let* ((flv (bound-and-true-p file-local-variables-alist))
                   (preset-rp (bound-and-true-p macher-agent-preset-request-params))
                   (was-server-tool-disabled
                    (or (bound-and-true-p macher-agent-disable-local-tools)
                        (macher-agent--stale-server-tool-request-params-p
                         (bound-and-true-p gptel--request-params) context orig-buf)))
                   (new-spec (macher-agent-lookup-skill-spec buf-gptel-preset context orig-buf)))
              (when (and preset-rp
                         (local-variable-p 'gptel--request-params orig-buf)
                         (equal gptel--request-params preset-rp)
                         (not (assq 'gptel--request-params flv)))
                (kill-local-variable 'gptel--request-params))
              (when (and was-server-tool-disabled
                         (null (bound-and-true-p gptel-use-tools))
                         (not (plist-get new-spec :disable-local-tools)))
                (setq-local gptel-use-tools (default-value 'gptel-use-tools)))
              (setq-local macher-agent-presets nil)
              (setq-local macher-agent-boot-directive nil)
              (setq-local macher-agent-force-boot-directive nil)
              (setq-local macher-agent-disable-local-tools nil)
              (setq-local macher-agent-preset-request-params nil)
              (run-hook-with-args 'macher-agent-preset-cleared-hook orig-buf context)
              nil)
          buffer-presets)))))

(defun macher-agent-pipe--hydrate-base-state (state)
  "Extract pristine local variables from target buffer into STATE."
  (cl-check-type state macher-agent-transmission-state)
  (let ((target-buf (or (macher-agent-transmission-state-target-buffer state)
                        (current-buffer))))
    (when (and target-buf (buffer-live-p target-buf))
      (with-current-buffer target-buf
        (let* ((active-context (or (macher-agent-transmission-state-context state)
                                   (macher-agent-resolve-context target-buf)))
               (flv (bound-and-true-p file-local-variables-alist))
               (buf-presets (bound-and-true-p macher-agent-presets))
               (active-preset (bound-and-true-p gptel--preset))
               (preset-spec (when (and (null buf-presets)
                                       (null (macher-agent-transmission-state-presets state))
                                       active-preset)
                              (let ((sp (macher-agent-lookup-skill-spec
                                         active-preset active-context target-buf)))
                                (when (and sp (not (plist-get sp :is-command)))
                                  sp))))
               (inherited (macher-agent-transmission-state-tools state))
               (local-p (local-variable-p 'gptel-tools target-buf))
               (buf-tools (when (boundp 'gptel-tools) gptel-tools))
               (was-toolless (buffer-local-value 'macher-agent-disable-local-tools target-buf))
               (tools-suppressed (and local-p (null buf-tools) (not was-toolless)))
               (merged-tools (unless tools-suppressed
                               (macher-agent--merge-tools inherited buf-tools)))
               (refreshed-tools
                (when merged-tools
                  (mapcar (lambda (tl)
                            (macher-agent--refresh-tool-struct tl active-context))
                          merged-tools))))
          (setf (macher-agent-transmission-state-backend state) (bound-and-true-p gptel-backend))
          (setf (macher-agent-transmission-state-model state) gptel-model)
          (setf (macher-agent-transmission-state-base-prompt state) gptel-system-prompt)
          (setf (macher-agent-transmission-state-compiled-prompt state) gptel-system-prompt)
          (setf (macher-agent-transmission-state-temperature state) (bound-and-true-p gptel-temperature))
          (setf (macher-agent-transmission-state-max-tokens state) (bound-and-true-p gptel-max-tokens))
          (setf (macher-agent-transmission-state-request-params state)
                (when (local-variable-p 'gptel--request-params target-buf)
                  (buffer-local-value 'gptel--request-params target-buf)))
          (setf (macher-agent-transmission-state-disable-local-tools state)
                (buffer-local-value 'macher-agent-disable-local-tools target-buf))
          (setf (macher-agent-transmission-state-tools state) refreshed-tools)
          (setf (macher-agent-transmission-state-known-presets state)
                (when (local-variable-p 'gptel--known-presets target-buf)
                  (buffer-local-value 'gptel--known-presets target-buf)))
          (when (and (null buf-presets)
                     (null (macher-agent-transmission-state-presets state))
                     (not (assq 'gptel--request-params flv))
                     (not (plist-member preset-spec :request-params))
                     (not (plist-get preset-spec :disable-local-tools))
                     (macher-agent--stale-server-tool-request-params-p
                      (macher-agent-transmission-state-request-params state)
                      active-context target-buf))
            (setf (macher-agent-transmission-state-request-params state) nil))
          (when preset-spec
            (when (and (macher-agent-transmission-state-disable-local-tools state)
                       (not (plist-get preset-spec :disable-local-tools)))
              (setf (macher-agent-transmission-state-disable-local-tools state) nil))
            (when (and (not (assq 'gptel--request-params flv))
                       (not (plist-member preset-spec :request-params))
                       (local-variable-p 'macher-agent-preset-request-params target-buf)
                       (buffer-local-value 'macher-agent-preset-request-params target-buf)
                       (equal (macher-agent-transmission-state-request-params state)
                              (buffer-local-value 'macher-agent-preset-request-params target-buf)))
              (setf (macher-agent-transmission-state-request-params state) nil))
            (let* ((has-flv-tools
                    (or (assq 'gptel--tool-names flv)
                        (assq 'gptel-tools flv)
                        (and (derived-mode-p 'org-mode)
                             (fboundp 'org-entry-get)
                             (org-entry-get (point-min) "GPTEL_TOOLS" 'selective))))
                   (has-flv-sys (assq 'gptel-system-prompt flv))
                   (has-parents (plist-get preset-spec :parents))
                   (raw-sys (unless has-flv-sys
                              (or (plist-get preset-spec :system)
                                  (plist-get preset-spec :system-message))))
                   (direct-sys
                    (when (and raw-sys
                               (not has-parents)
                               (not (and (consp raw-sys) (keywordp (car raw-sys)))))
                      (cond
                       ((stringp raw-sys) raw-sys)
                       ((and (symbolp raw-sys) (not (functionp raw-sys)))
                        (or (alist-get raw-sys (bound-and-true-p gptel-directives))
                            raw-sys))
                       ((consp raw-sys) raw-sys)
                       (t nil))))
                   (filtered-spec (copy-sequence preset-spec)))
              (setq filtered-spec (plist-put filtered-spec :name (symbol-name active-preset)))
              (when (assq 'gptel-model flv)
                (cl-remf filtered-spec :model))
              (when (or (assq 'gptel-backend flv) (assq 'gptel--backend-name flv))
                (cl-remf filtered-spec :backend))
              (when (assq 'gptel-temperature flv)
                (cl-remf filtered-spec :temperature))
              (when (assq 'gptel-max-tokens flv)
                (cl-remf filtered-spec :max-tokens))
              (when (assq 'gptel--request-params flv)
                (cl-remf filtered-spec :request-params))
              (when (or has-flv-sys direct-sys)
                (cl-remf filtered-spec :system)
                (cl-remf filtered-spec :system-message))
              (when (or tools-suppressed has-flv-tools)
                (cl-remf filtered-spec :tools)
                (cl-remf filtered-spec :allowed-tools))
              (let ((composed
                     (macher-agent-compose-payload
                      (list :known-presets (macher-agent-transmission-state-known-presets state)
                            :backend (macher-agent-transmission-state-backend state)
                            :model (macher-agent-transmission-state-model state)
                            :temperature (macher-agent-transmission-state-temperature state)
                            :max-tokens (macher-agent-transmission-state-max-tokens state)
                            :request-params (macher-agent-transmission-state-request-params state)
                            :disable-local-tools (macher-agent-transmission-state-disable-local-tools state)
                            :system (or direct-sys
                                        (macher-agent-transmission-state-base-prompt state))
                            :tools refreshed-tools)
                      (list filtered-spec))))
                (setf (macher-agent-transmission-state-model state) (plist-get composed :model))
                (setf (macher-agent-transmission-state-backend state) (plist-get composed :backend))
                (setf (macher-agent-transmission-state-temperature state) (plist-get composed :temperature))
                (setf (macher-agent-transmission-state-max-tokens state) (plist-get composed :max-tokens))
                (unless (assq 'gptel--request-params flv)
                  (setf (macher-agent-transmission-state-request-params state)
                        (plist-get composed :request-params)))
                (setf (macher-agent-transmission-state-disable-local-tools state)
                      (plist-get composed :disable-local-tools))
                (unless has-flv-sys
                  (let ((final-sys (or direct-sys (plist-get composed :system))))
                    (setf (macher-agent-transmission-state-base-prompt state) final-sys)
                    (setf (macher-agent-transmission-state-compiled-prompt state) final-sys)))
                (if (macher-agent-transmission-state-disable-local-tools state)
                    (setf (macher-agent-transmission-state-tools state) nil)
                  (when (and (not tools-suppressed) (not has-flv-tools))
                    (setf (macher-agent-transmission-state-tools state)
                          (mapcar (lambda (tl)
                                    (macher-agent--refresh-tool-struct tl active-context))
                                  (plist-get composed :tools))))))))
          (when (macher-agent-transmission-state-disable-local-tools state)
            (setf (macher-agent-transmission-state-tools state) nil))))))
  state)

(defun macher-agent-pipe--apply-skills-and-presets (state)
  "Merge active presets and transmission skills into STATE."
  (cl-check-type state macher-agent-transmission-state)
  (let ((combined-modules (macher-agent-transmission-state-skills state))
        (target-buf (macher-agent-transmission-state-target-buffer state)))
    (when combined-modules
      (let* ((known (macher-agent-transmission-state-known-presets state))
             (payload-plist (list :known-presets known
                                  :backend (macher-agent-transmission-state-backend state)
                                  :model (macher-agent-transmission-state-model state)
                                  :system (macher-agent-transmission-state-base-prompt state)
                                  :tools (macher-agent-transmission-state-tools state)
                                  :temperature (macher-agent-transmission-state-temperature state)
                                  :max-tokens (macher-agent-transmission-state-max-tokens state)
                                  :request-params (macher-agent-transmission-state-request-params state)
                                  :disable-local-tools (macher-agent-transmission-state-disable-local-tools state)))
             (composed (if (and target-buf (buffer-live-p target-buf))
                           (with-current-buffer target-buf
                             (macher-agent-compose-payload payload-plist combined-modules))
                         (macher-agent-compose-payload payload-plist combined-modules))))
        (when (plist-member composed :system)
          (setf (macher-agent-transmission-state-base-prompt state) (plist-get composed :system)))
        (when (plist-get composed :backend)
          (setf (macher-agent-transmission-state-backend state) (plist-get composed :backend)))
        (when (plist-get composed :model)
          (setf (macher-agent-transmission-state-model state) (plist-get composed :model)))
        (when (plist-get composed :temperature)
          (setf (macher-agent-transmission-state-temperature state) (plist-get composed :temperature)))
        (when (plist-get composed :max-tokens)
          (setf (macher-agent-transmission-state-max-tokens state) (plist-get composed :max-tokens)))
        (when (plist-member composed :request-params)
          (setf (macher-agent-transmission-state-request-params state) (plist-get composed :request-params)))
        (when (plist-member composed :disable-local-tools)
          (setf (macher-agent-transmission-state-disable-local-tools state)
                (plist-get composed :disable-local-tools)))
        (if (macher-agent-transmission-state-disable-local-tools state)
            (setf (macher-agent-transmission-state-tools state) nil)
          (when (plist-member composed :tools)
            (setf (macher-agent-transmission-state-tools state) (plist-get composed :tools)))))))
  state)

(defun macher-agent-pipe--inject-dynamic-context-tools (state)
  "Inject dynamic context tools into STATE when buffer exceeds snip budget."
  (cl-check-type state macher-agent-transmission-state)
  (unless (macher-agent-transmission-state-disable-local-tools state)
    (let* ((target-buf (or (macher-agent-transmission-state-target-buffer state)
                           (current-buffer)))
           (max-chars (macher-agent-get-context-window-chars
                       target-buf (macher-agent-transmission-state-model state)))
           (buf-size (if (and target-buf (buffer-live-p target-buf))
                         (max (with-current-buffer target-buf (buffer-size))
                              (if (functionp macher-agent-history-chars-function)
                                  (funcall macher-agent-history-chars-function target-buf)
                                0))
                       0)))
      (when (> buf-size max-chars)
        (let ((ctx (or (macher-agent-transmission-state-context state)
                       (macher-agent-resolve-context target-buf))))
          (setf (macher-agent-transmission-state-tools state)
                (macher-agent--ensure-tool-in-list
                 (macher-agent-transmission-state-tools state)
                 "search_conversation_history" ctx target-buf
                 'macher-agent-search-conversation-history-tool))))))
  state)

(defun macher-agent-pipe--process-hidden-blocks (state)
  "Strip UI-specific or hidden metadata from STATE before transmission."
  (cl-check-type state macher-agent-transmission-state)
  state)

(defun macher-agent-pipe--auto-retain-use-skill (state)
  "Retain `use_skill' in STATE when target buffer has cached presets."
  (cl-check-type state macher-agent-transmission-state)
  (unless (macher-agent-transmission-state-disable-local-tools state)
    (let ((target-buf (or (macher-agent-transmission-state-target-buffer state)
                          (current-buffer))))
      (when (macher-agent-has-cached-skill-state-p target-buf)
        (let ((ctx (or (macher-agent-transmission-state-context state)
                       (macher-agent-resolve-context target-buf))))
          (setf (macher-agent-transmission-state-tools state)
                (macher-agent--ensure-tool-in-list
                 (macher-agent-transmission-state-tools state)
                 "use_skill" ctx target-buf 'macher-agent-use-skill-tool))))))
  state)

(defun macher-agent-pipe--auto-enable-task-tool (state)
  "Auto-enable `submit_task_result' in STATE when a task or route is active."
  (cl-check-type state macher-agent-transmission-state)
  (unless (macher-agent-transmission-state-disable-local-tools state)
    (let* ((target-buf (or (macher-agent-transmission-state-target-buffer state)
                           (current-buffer)))
           (has-task (when (and target-buf (buffer-live-p target-buf))
                       (or (buffer-local-value 'macher-agent-routing-stack target-buf)
                           (buffer-local-value 'macher-agent-current-task-id target-buf)))))
      (when has-task
        (let ((ctx (or (macher-agent-transmission-state-context state)
                       (macher-agent-resolve-context target-buf))))
          (setf (macher-agent-transmission-state-tools state)
                (macher-agent--ensure-tool-in-list
                 (macher-agent-transmission-state-tools state)
                 "submit_task_result" ctx target-buf 'macher-agent-submit-task-result-tool))))))
  state)

(defun macher-agent-pipe--init-core-directives (state)
  "Append core tool directives to STATE when corresponding tools are active."
  (cl-check-type state macher-agent-transmission-state)
  (let ((tools (macher-agent-transmission-state-tools state)))
    (when (cl-some (lambda (tool)
                     (equal (macher-agent-canonical-tool-name tool) "submit_task_result"))
                   tools)
      (push "CRITICAL DIRECTIVE: You MUST use the `submit_task_result` tool to submit your final answer when you are completely finished. Do NOT output your final answer as standard text. IMMEDIATELY STOP after."
            (macher-agent-transmission-state-directives state)))
    (when (cl-some (lambda (tool)
                     (equal (macher-agent-canonical-tool-name tool) "search_conversation_history"))
                   tools)
      (let ((directive "CRITICAL DIRECTIVE: Early conversation history has been truncated. You MUST use the `search_conversation_history` tool to retrieve missing context if necessary."))
        (unless (member directive (macher-agent-transmission-state-directives state))
          (push directive (macher-agent-transmission-state-directives state))))))
  state)

(defun macher-agent-pipe--append-boot-directive (state)
  "Append boot directive to STATE struct."
  (cl-check-type state macher-agent-transmission-state)
  (let* ((target-buf (or (macher-agent-transmission-state-target-buffer state)
                         (current-buffer)))
         (boot-dir (when (and target-buf (buffer-live-p target-buf))
                     (with-current-buffer target-buf
                       (bound-and-true-p macher-agent-boot-directive))))
         (forced (when (and target-buf (buffer-live-p target-buf))
                   (buffer-local-value 'macher-agent-force-boot-directive target-buf))))
    (when (and boot-dir (stringp boot-dir) (not (string-empty-p boot-dir))
               target-buf
               (or forced
                   (not (if (functionp macher-agent-has-prior-response-function)
                            (funcall macher-agent-has-prior-response-function target-buf)
                          (with-current-buffer target-buf
                            (text-property-any (point-min) (point-max) 'gptel 'response))))))
      (push boot-dir (macher-agent-transmission-state-directives state))
      (when (and forced
                 (macher-agent-transmission-state-consume-boot-directive state)
                 (buffer-live-p target-buf))
        (with-current-buffer target-buf
          (setq-local macher-agent-force-boot-directive nil)))))
  state)

(defun macher-agent-pipe--inject-skill-directive (state)
  "Inject available non-command skills into STATE when `use_skill' is active."
  (cl-check-type state macher-agent-transmission-state)
  (let* ((tools (macher-agent-transmission-state-tools state))
         (has-use-skill (cl-some (lambda (tool)
                                   (equal (macher-agent-canonical-tool-name tool) "use_skill"))
                                 tools)))
    (when has-use-skill
      (let* ((target-buf (macher-agent-transmission-state-target-buffer state))
             (buf (if (and target-buf (buffer-live-p target-buf))
                      target-buf
                    (current-buffer)))
             (ctx (or (macher-agent-transmission-state-context state)
                      (macher-agent-resolve-context target-buf)))
             (buffer-presets
              (or (and (local-variable-p 'gptel--known-presets buf)
                       (buffer-local-value 'gptel--known-presets buf))
                  (and (macher-agent-valid-context-p ctx)
                       (macher-agent-workspace-skills-alist ctx))
                  (and (local-variable-p 'macher-agent-presets buf)
                       (buffer-local-value 'macher-agent-presets buf))
                  (macher-agent-transmission-state-known-presets state)
                  (macher-agent-transmission-state-presets state)))
             (presets-list (if (and buffer-presets (atom buffer-presets))
                               (list buffer-presets)
                             buffer-presets))
             (seen (make-hash-table :test 'equal))
             (skill-lines nil))
        (dolist (entry presets-list)
          (let* ((sym (if (consp entry) (car entry) entry))
                 (base-spec (when (and (consp entry) (listp (cdr entry))) (cdr entry)))
                 (lookup-spec (when (or (symbolp sym) (stringp sym))
                                (macher-agent-lookup-skill-spec sym ctx target-buf)))
                 (spec (if (symbolp sym)
                           (when (or base-spec lookup-spec)
                             (macher-agent-merge-preset-meta sym base-spec lookup-spec))
                         (or base-spec lookup-spec)))
                 (is-cmd (and (listp spec) (plist-get spec :is-command)))
                 (toolless (and (listp spec) (plist-get spec :disable-local-tools)))
                 (name (cond ((symbolp sym) (symbol-name sym))
                             ((stringp sym) sym)
                             (t (format "%s" sym)))))
            (unless (or is-cmd toolless (gethash name seen))
              (puthash name t seen)
              (let ((desc (cond
                           ((and (listp spec) (plist-get spec :description))
                            (plist-get spec :description))
                           ((and (consp entry) (stringp (cdr entry)))
                            (cdr entry))
                           (t nil))))
                (push (if (and desc (stringp desc) (not (string-empty-p (string-trim desc))))
                          (format "- %s: %s" name (string-trim desc))
                        (format "- %s" name))
                      skill-lines)))))
        (let* ((skills-text (if skill-lines
                                (string-join (nreverse skill-lines) "\n")
                              ""))
               (directive (if (and skills-text (not (string-empty-p skills-text)))
                              (format "<available_skills>\n%s\n</available_skills>" skills-text)
                            "<available_skills>\n</available_skills>")))
          (push directive (macher-agent-transmission-state-directives state))))))
  state)

(defun macher-agent-pipe--compile-directives (state)
  "Compile collected directives in STATE and append them to base prompt."
  (cl-check-type state macher-agent-transmission-state)
  (let ((dirs (nreverse (macher-agent-transmission-state-directives state)))
        (sys (macher-agent-transmission-state-base-prompt state)))
    (if dirs
        (let ((compiled-directives (string-join dirs "\n\n")))
          (setf (macher-agent-transmission-state-compiled-prompt state)
                (if (and sys (not (string-empty-p sys)))
                    (concat sys "\n\n" compiled-directives)
                  compiled-directives)))
      (setf (macher-agent-transmission-state-compiled-prompt state) sys)))
  state)

(defun macher-agent--interpolate-command-body (body user-args)
  "Interpolate USER-ARGS into command BODY in a single pass."
  (let* ((args-list (cond
                     ((listp user-args) user-args)
                     ((stringp user-args)
                      (let ((trimmed (string-trim user-args)))
                        (if (string-empty-p trimmed)
                            nil
                          (or (ignore-errors (split-string-and-unquote trimmed))
                              (split-string trimmed)))))
                     (t nil)))
         (full-args (if (stringp user-args)
                        (string-trim user-args)
                      (mapconcat #'identity (or args-list nil) " "))))
    (replace-regexp-in-string
     "\\$\\(arguments\\|args\\|[1-9][0-9]*\\)\\b"
     (lambda (match)
       (let ((token (substring match 1)))
         (cond
          ((or (string= token "arguments") (string= token "args"))
           full-args)
          (t
           (let ((idx (1- (string-to-number token))))
             (if (and (>= idx 0) (< idx (length args-list)))
                 (nth idx args-list)
               match))))))
     body t t)))

(defun macher-agent--compile-transmission-payload (orig-buf presets skills redirected-skill &optional context consume-boot)
  "Compile transmission payload for live ORIG-BUF.
Applies PRESETS, SKILLS, and REDIRECTED-SKILL with optional CONTEXT and
CONSUME-BOOT mode."
  (cl-check-type orig-buf buffer)
  (let* ((active-context (or context (macher-agent-resolve-context orig-buf)))
         (known (when (buffer-live-p orig-buf)
                  (buffer-local-value 'gptel--known-presets orig-buf)))
         (clean-skills (seq-remove (lambda (s)
                                     (let ((spec (if (listp s) s
                                                   (macher-agent-lookup-skill-spec
                                                    s active-context orig-buf known t))))
                                       (plist-get spec :is-command)))
                                   skills))
         (initial-state (make-macher-agent-transmission-state
                         :target-buffer orig-buf
                         :presets presets
                         :skills clean-skills
                         :redirected-skill redirected-skill
                         :context active-context
                         :consume-boot-directive (if (null consume-boot)
                                                     t
                                                   (not (eq consume-boot :preserve)))))
         (all-steps (macher-agent-get-pipeline-steps 'transmission)))
    (seq-reduce (lambda (st pipe-fn)
                  (cl-check-type st macher-agent-transmission-state)
                  (if (functionp pipe-fn)
                      (funcall pipe-fn st)
                    st))
                all-steps
                initial-state)))

(defun macher-agent-assign-missing-buffer-tool-ids ()
  "Assign deterministic IDs to `(tool . nil)' regions in current buffer.
Returns `(COUNTS . USED)' hash tables tracking per-tool call counts and IDs."
  (let ((counts (make-hash-table :test 'equal))
        (used (make-hash-table :test 'equal))
        (inhibit-read-only t))
    (save-excursion
      (goto-char (point-min))
      (while (< (point) (point-max))
        (let ((prop (get-char-property (point) 'gptel))
              (next (next-single-property-change (point) 'gptel nil (point-max))))
          (when (and (consp prop) (eq (car prop) 'tool))
            (let* ((form (save-excursion (ignore-errors (read (current-buffer)))))
                   (tname (or (and (listp form) (plist-get form :name)) "tool"))
                   (n (1+ (gethash tname counts 0)))
                   (existing-id (cdr prop))
                   (chosen-id
                    (or existing-id
                        (let ((cand (if (= n 1)
                                        (format "call_%s" tname)
                                      (format "call_%s_%d" tname n))))
                          (while (gethash cand used)
                            (setq n (1+ n)
                                  cand (format "call_%s_%d" tname n)))
                          cand))))
              (puthash tname n counts)
              (puthash (format "%s" chosen-id) t used)
              (unless existing-id
                (put-text-property (point) next 'gptel (cons 'tool chosen-id)))))
          (goto-char next))))
    (cons counts used)))

(defun macher-agent-ensure-tool-use-ids (tool-use &optional counts used)
  "Assign deterministic `:id' values to entries in TOOL-USE lacking one.
Uses optional COUNTS and USED tables from prior buffer tool blocks."
  (when (and (listp tool-use) tool-use)
    (let ((counts (or counts (make-hash-table :test 'equal)))
          (used (or used (make-hash-table :test 'equal))))
      (dolist (tc tool-use)
        (when-let* ((id (and (macher-agent-plist-p tc) (plist-get tc :id))))
          (puthash (format "%s" id) t used)))
      (dolist (tc tool-use)
        (when (and (macher-agent-plist-p tc) (not (plist-get tc :id)))
          (let* ((tname (or (plist-get tc :name) "tool"))
                 (n (1+ (gethash tname counts 0)))
                 (cand (if (= n 1)
                           (format "call_%s" tname)
                         (format "call_%s_%d" tname n))))
            (while (gethash cand used)
              (setq n (1+ n)
                    cand (format "call_%s_%d" tname n)))
            (puthash tname n counts)
            (puthash cand t used)
            (plist-put tc :id cand)))))))

(defun macher-agent-merge-parallel-open-prompts (items)
  "Merge consecutive ITEMS sharing a `:role' by concatenating vector fields."
  (let ((acc nil))
    (dolist (item items (nreverse acc))
      (let ((prev (car acc))
            (role (and (listp item) (plist-get item :role))))
        (if (and role (listp prev) (equal role (plist-get prev :role)))
            (let ((merged (copy-sequence prev))
                  (tail item))
              (while (consp tail)
                (let ((k (pop tail))
                      (v (pop tail)))
                  (when (and (vectorp v) (vectorp (plist-get merged k)))
                    (setq merged (plist-put merged k (vconcat (plist-get merged k) v))))))
              (setcar acc merged))
          (push item acc))))))

(defun macher-agent-existing-prompts-from-data (data)
  "Extract non-system prompt list from encoded request DATA."
  (let ((vec (cond
              ((plist-member data :contents) (plist-get data :contents))
              ((plist-member data :input) (plist-get data :input))
              ((plist-member data :messages) (plist-get data :messages)))))
    (when (or (vectorp vec) (listp vec))
      (cl-remove-if
       (lambda (msg)
         (and (listp msg)
              (member (plist-get msg :role) '("system" "developer"))))
       (append vec nil)))))

(defun macher-agent-build-prompts-from-buffer (buf backend tool-use &optional info)
  "Build BACKEND prompt list from BUF and open TOOL-USE calls using FSM INFO."
  (let* ((tracking (and (macher-agent-plist-p info) (plist-get info :tracking-marker)))
         (pos (and (macher-agent-plist-p info) (plist-get info :position)))
         (end-pos (when (and (bufferp buf) (buffer-live-p buf))
                    (or (and (markerp tracking) (eq (marker-buffer tracking) buf)
                             (marker-position tracking))
                        (and (markerp pos) (eq (marker-buffer pos) buf)
                             (marker-position pos)))))
         (id-tables-cell (list nil))
         (prompts
          (when (and (bufferp buf) (buffer-live-p buf)
                     (fboundp 'gptel--create-prompt-buffer))
            (with-current-buffer buf
              (save-excursion
                (goto-char (or end-pos (point-max)))
                (let* ((mark-active nil)
                       (copy-buf (gptel--create-prompt-buffer (point))))
                  (unwind-protect
                      (with-current-buffer copy-buf
                        (setcar id-tables-cell (macher-agent-assign-missing-buffer-tool-ids))
                        (setq-local gptel-track-response t)
                        (setq-local gptel-backend backend)
                        (goto-char (point-max))
                        (unless (string-blank-p
                                 (buffer-substring-no-properties (point-min) (point-max)))
                          (gptel--parse-buffer
                           backend
                           (and (bound-and-true-p gptel--num-messages-to-send)
                                (* 2 gptel--num-messages-to-send)))))
                    (when (buffer-live-p copy-buf)
                      (kill-buffer copy-buf))))))))
         (id-tables (car id-tables-cell))
         (_ (macher-agent-ensure-tool-use-ids
             tool-use (car id-tables) (cdr id-tables)))
         (open-prompts
          (when (and tool-use (fboundp 'gptel--parse-list-and-insert))
            (macher-agent-merge-parallel-open-prompts
             (with-temp-buffer
               (setq-local gptel-track-response t)
               (setq-local gptel-backend backend)
               (let ((acc nil))
                 (dolist (tc tool-use (nreverse acc))
                   (erase-buffer)
                   (gptel--parse-list-and-insert
                    (list (cons 'tool
                                (list :id (plist-get tc :id)
                                      :name (plist-get tc :name)
                                      :args (plist-get tc :args)
                                      :result "pending"))))
                   (goto-char (point-max))
                   (dolist (p (butlast (gptel--parse-buffer backend nil)))
                     (push p acc)))))))))
    (append prompts open-prompts)))

(defun macher-agent--flatten-prompt-tool-regions ()
  "Convert `(tool . _)' `gptel' properties in prompt buffer to `response'.
Deletes `'ignore' spans so adjacent `'response' regions coalesce."
  (let ((inhibit-read-only t)
        (ignore-ranges nil)
        (pos (point-min)))
    (while (< pos (point-max))
      (let ((prop (get-char-property pos 'gptel))
            (next (next-single-property-change pos 'gptel nil (point-max))))
        (cond
         ((and (consp prop) (eq (car prop) 'tool))
          (put-text-property pos next 'gptel 'response))
         ((eq prop 'ignore)
          (push (cons pos next) ignore-ranges)))
        (setq pos next)))
    (dolist (rng ignore-ranges)
      (delete-region (car rng) (cdr rng)))))

(defun macher-agent-sanitize-prompts-for-toolless (prompts)
  "Flatten Gemini `:parts' tool structures in PROMPTS to plain text."
  (when (listp prompts)
    (macher-agent-merge-parallel-open-prompts
     (delq nil
           (mapcar
            (lambda (msg)
              (if (and (listp msg) (vectorp (plist-get msg :parts)))
                  (let* ((parts (plist-get msg :parts))
                         (changed nil)
                         (new-parts
                          (vconcat
                           (delq nil
                                 (mapcar
                                  (lambda (part)
                                    (cond
                                     ((and (listp part) (plist-get part :thought))
                                      (setq changed t)
                                      nil)
                                     ((and (listp part) (plist-member part :functionCall))
                                      (setq changed t)
                                      (let ((fc (plist-get part :functionCall)))
                                        (list :text
                                              (format "[Prior tool call %s(%S)]"
                                                      (or (plist-get fc :name) "tool")
                                                      (plist-get fc :args)))))
                                     ((and (listp part) (plist-member part :functionResponse))
                                      (setq changed t)
                                      (let* ((fr (plist-get part :functionResponse))
                                             (inner (plist-get fr :response))
                                             (content (if (listp inner)
                                                          (plist-get inner :content)
                                                        inner)))
                                        (list :text
                                              (format "[Prior tool result %s: %s]"
                                                      (or (plist-get fr :name) "tool")
                                                      (or content "")))))
                                     ((and (listp part) (plist-member part :thoughtSignature))
                                      (setq changed t)
                                      (let ((clean (copy-sequence part)))
                                        (cl-remf clean :thoughtSignature)
                                        (unless (string-empty-p (or (plist-get clean :text) ""))
                                          clean)))
                                     (t part)))
                                  parts)))))
                    (if changed
                        (when (> (length new-parts) 0)
                          (plist-put (copy-sequence msg) :parts new-parts))
                      msg))
                msg))
            prompts)))))

(defun macher-agent--resolve-backend-url (backend model info)
  "Resolve URL string for BACKEND and MODEL given FSM INFO, or nil."
  (when (and backend (fboundp 'gptel-backend-p) (gptel-backend-p backend))
    (let* ((gptel-backend backend)
           (gptel-model (or model (plist-get info :model) (bound-and-true-p gptel-model)))
           (gptel-stream (plist-get info :stream))
           (effective-info (if (and (macher-agent-plist-p info)
                                    (eq (plist-get info :backend) backend))
                               info
                             (plist-put (copy-sequence (and (macher-agent-plist-p info) info))
                                        :backend backend)))
           (raw-url (gptel-backend-url backend)))
      (cond
       ((stringp raw-url) raw-url)
       ((functionp raw-url)
        (ignore-errors
          (condition-case nil
              (funcall raw-url effective-info)
            (wrong-number-of-arguments
             (funcall raw-url)))))
       (t nil)))))

(defun macher-agent--sync-fsm-request-data (fsm compiled-prompt normalized-tools &optional model backend prev-backend)
  "Synchronise `:data', `:stream', `:tool-use', and `:url' on FSM.
Rebuilds `:data' natively via `gptel--request-data' using COMPILED-PROMPT,
NORMALIZED-TOOLS, MODEL, and BACKEND, tracking transitions from PREV-BACKEND."
  (when (and fsm (fboundp 'gptel-fsm-info))
    (let* ((info (gptel-fsm-info fsm))
           (is-plist (macher-agent-plist-p info))
           (data (when is-plist (plist-get info :data)))
           (info-backend (when is-plist (plist-get info :backend)))
           (effective-backend (when is-plist
                                (or backend
                                    info-backend
                                    (bound-and-true-p gptel-backend))))
           (effective-model (or model
                                (when is-plist (plist-get info :model))
                                (bound-and-true-p gptel-model)))
           (model-sym (cond ((symbolp effective-model) effective-model)
                            ((stringp effective-model) (intern effective-model))
                            (t effective-model)))
           (effective-prev-backend (or prev-backend info-backend))
           (backend-changed-p (and effective-backend effective-prev-backend
                                   (not (eq effective-backend effective-prev-backend))))
           (disable-local-tools (and is-plist (plist-get info :disable-local-tools)))
           (has-req-params (and is-plist (plist-member info :request-params)))
           (req-params (when has-req-params (plist-get info :request-params)))
           (effective-tools (unless disable-local-tools normalized-tools))
           (info-updated nil))
      (when is-plist
        (when backend-changed-p
          (let ((tbuf (plist-get info :buffer)))
            (when (and (bufferp tbuf) (buffer-live-p tbuf))
              (run-hook-with-args 'macher-agent-backend-changed-hook tbuf)
              (setq info (gptel-fsm-info fsm)))))
        (when (and backend (not (eq backend info-backend)))
          (unless info-updated (setq info (copy-sequence info)))
          (setq info (plist-put info :backend backend)
                info-updated t))
        (when (and model (not (eq model (plist-get info :model))))
          (unless info-updated (setq info (copy-sequence info)))
          (setq info (plist-put info :model model)
                info-updated t))
        (when (and disable-local-tools (plist-get info :tools))
          (unless info-updated (setq info (copy-sequence info)))
          (setq info (plist-put info :tools nil)
                info-updated t))
        (cond
         ((and effective-tools
               (eq (bound-and-true-p gptel-use-tools) 'force)
               (not (eq (plist-get info :use-tools) 'force)))
          (unless info-updated (setq info (copy-sequence info)))
          (setq info (plist-put info :use-tools 'force)
                info-updated t))
         ((and (null effective-tools)
               (plist-member info :use-tools))
          (unless info-updated (setq info (copy-sequence info)))
          (cl-remf info :use-tools)
          (setq info-updated t)))
        (when (and effective-backend
                   (fboundp 'gptel-backend-p)
                   (gptel-backend-p effective-backend)
                   (fboundp 'gptel-backend-stream))
          (cond
           ((not (gptel-backend-stream effective-backend))
            (when (plist-member info :stream)
              (unless info-updated (setq info (copy-sequence info)))
              (cl-remf info :stream)
              (setq info-updated t)))
           ((and backend-changed-p
                 effective-prev-backend
                 (gptel-backend-p effective-prev-backend)
                 (not (gptel-backend-stream effective-prev-backend))
                 (gptel-backend-stream effective-backend)
                 (bound-and-true-p gptel-stream)
                 (bound-and-true-p gptel-use-curl)
                 (not (plist-get info :stream)))
            (let* ((model-params (when (fboundp 'gptel--model-request-params)
                                   (gptel--model-request-params model-sym)))
                   (stream-spec (plist-get model-params :stream)))
              (when (or (not (memq :stream model-params))
                        (and stream-spec (not (eq stream-spec :json-false))))
                (unless info-updated (setq info (copy-sequence info)))
                (setq info (plist-put info :stream t)
                      info-updated t)))))))
      (cond
       ((and (listp data)
             (keywordp (car data))
             effective-backend
             (fboundp 'gptel-backend-p)
             (gptel-backend-p effective-backend)
             (fboundp 'gptel--request-data))
        (let* ((gptel-backend effective-backend)
               (gptel-model model-sym)
               (gptel-system-prompt
                (when (and (stringp compiled-prompt)
                           (not (string-empty-p compiled-prompt)))
                  compiled-prompt))
               (gptel-tools effective-tools)
               (gptel-use-tools
                (if effective-tools
                    (if (or (eq (bound-and-true-p gptel-use-tools) 'force)
                            (eq (plist-get info :use-tools) 'force))
                        'force
                      (or (bound-and-true-p gptel-use-tools) t))
                  nil))
               (gptel--request-params
                (if has-req-params
                    req-params
                  (bound-and-true-p gptel--request-params)))
               (gptel-stream (plist-get info :stream))
               (gptel-temperature (or (plist-get info :temperature)
                                      (bound-and-true-p gptel-temperature)))
               (gptel-max-tokens (or (plist-get info :max-tokens)
                                     (bound-and-true-p gptel-max-tokens)))
               (rebuild-fn (if (functionp macher-agent-rebuild-prompts-function)
                               macher-agent-rebuild-prompts-function
                             #'macher-agent-build-prompts-from-buffer))
               (raw-prompts
                (if backend-changed-p
                    (funcall rebuild-fn
                             (plist-get info :buffer)
                             effective-backend
                             (unless disable-local-tools (plist-get info :tool-use))
                             info)
                  (or (macher-agent-existing-prompts-from-data data)
                      (funcall rebuild-fn
                               (plist-get info :buffer)
                               effective-backend
                               (unless disable-local-tools (plist-get info :tool-use))
                               info))))
               (prompts
                (if (and disable-local-tools
                         (eq (type-of effective-backend) 'gptel-gemini))
                    (macher-agent-sanitize-prompts-for-toolless raw-prompts)
                  raw-prompts))
               (reencoded (condition-case nil
                              (gptel--request-data effective-backend prompts)
                            (error nil))))
          (when (and (listp reencoded) (keywordp (car reencoded)))
            (unless info-updated (setq info (copy-sequence info)))
            (setq info (plist-put info :data reencoded)
                  info-updated t))))
       ((and (null effective-backend)
             (listp data)
             (keywordp (car data))
             (stringp compiled-prompt)
             (plist-member data :system))
        (unless info-updated (setq info (copy-sequence info)))
        (setq info (plist-put info :data
                              (plist-put (copy-sequence data) :system compiled-prompt))
              info-updated t)))
      (when (and effective-backend
                 (fboundp 'gptel-backend-p)
                 (gptel-backend-p effective-backend)
                 (or backend-changed-p
                     (plist-member info :url)
                     (functionp (gptel-backend-url effective-backend))))
        (let ((resolved-url (macher-agent--resolve-backend-url
                             effective-backend effective-model info)))
          (if resolved-url
              (progn
                (unless info-updated
                  (setq info (copy-sequence info)))
                (setq info (plist-put info :url resolved-url)
                      info-updated t))
            (when (plist-member info :url)
              (unless info-updated
                (setq info (copy-sequence info)))
              (cl-remf info :url)
              (setq info-updated t)))))
      (when info-updated
        (macher-agent-set-fsm-info fsm info)))))

(defun macher-agent--resolve-active-preset-for-buffer (buffer-presets ctx target-buf)
  "Return the primary active preset symbol for TARGET-BUF, or nil.
Inspects BUFFER-PRESETS and CTX."
  (if buffer-presets
      (macher-agent-primary-preset-symbol buffer-presets ctx target-buf t)
    (bound-and-true-p gptel--preset)))

(defun macher-agent-recompile-and-sync-buffer-turn (target-buf &optional context)
  "Recompile transmission state for TARGET-BUF using CONTEXT and sync FSM.
Leaves the buffer prompt unmodified."
  (when (and (bufferp target-buf) (buffer-live-p target-buf))
    (with-current-buffer target-buf
      (let* ((ctx (or context (macher-agent-resolve-context target-buf)))
             (flv (bound-and-true-p file-local-variables-alist))
             (active-fsm (bound-and-true-p macher-agent-active-fsm))
             (fsm-info (when (and active-fsm (fboundp 'gptel-fsm-info))
                         (ignore-errors (gptel-fsm-info active-fsm))))
             (matching-fsm (when (and active-fsm
                                      (macher-agent-plist-p fsm-info)
                                      (eq (plist-get fsm-info :buffer) target-buf))
                             active-fsm))
             (has-live-request-data
              (when matching-fsm
                (let ((d (plist-get fsm-info :data)))
                  (and (listp d) (keywordp (car d))))))
             (buffer-presets (macher-agent--reconcile-diverged-presets target-buf ctx))
             (active-preset-sym (macher-agent--resolve-active-preset-for-buffer
                                 buffer-presets ctx target-buf))
             (active-preset-spec (when active-preset-sym
                                   (let ((sp (macher-agent-lookup-skill-spec
                                              active-preset-sym ctx target-buf)))
                                     (when (and sp (not (plist-get sp :is-command)))
                                       sp)))))
        (when (and (local-variable-p 'gptel-tools target-buf)
                   (listp gptel-tools)
                   gptel-tools)
          (setq-local gptel-tools
                      (mapcar (lambda (tl)
                                (macher-agent--refresh-tool-struct tl ctx))
                              gptel-tools)))
        (when (and active-preset-spec
                   (not (assq 'gptel-system-prompt flv)))
          (when-let* ((raw-sys (or (plist-get active-preset-spec :system)
                                   (plist-get active-preset-spec :system-message)))
                      ((stringp raw-sys)))
            (setq-local gptel-system-prompt raw-sys)))
        (let* ((known (bound-and-true-p gptel--known-presets))
               (use-skill-active (macher-agent-has-cached-skill-state-p target-buf))
               (fsm-inline-skills (when (and matching-fsm (not use-skill-active))
                                    (plist-get fsm-info :inline-skills)))
               (fsm-redirected-skill (when (and matching-fsm (not use-skill-active))
                                       (plist-get fsm-info :redirected-skill)))
               (has-ephemeral-inline (or fsm-inline-skills fsm-redirected-skill))
               (tx-skills (macher-agent--transformer-resolve-skills
                           buffer-presets fsm-inline-skills known ctx target-buf))
               (state (macher-agent--compile-transmission-payload
                       target-buf buffer-presets tx-skills fsm-redirected-skill ctx
                       (if has-live-request-data t :preserve)))
               (norm-tools (unless (macher-agent-transmission-state-disable-local-tools state)
                             (macher-agent-normalize-tools
                              (macher-agent-transmission-state-tools state))))
               (resolved-model (macher-agent-transmission-state-model state))
               (resolved-backend (macher-agent-transmission-state-backend state)))
          (setf (macher-agent-transmission-state-tools state) norm-tools)
          (unless has-ephemeral-inline
            (if (macher-agent-transmission-state-disable-local-tools state)
                (setq-local gptel-tools nil)
              (when use-skill-active
                (setq-local gptel-tools
                            (macher-agent--ensure-tool-in-list
                             gptel-tools "use_skill" ctx target-buf 'macher-agent-use-skill-tool))))
            (unless (assq 'gptel--request-params flv)
              (let ((rp (macher-agent-transmission-state-request-params state)))
                (if rp
                    (progn
                      (setq-local gptel--request-params rp)
                      (setq-local macher-agent-preset-request-params rp))
                  (kill-local-variable 'gptel--request-params)
                  (setq-local macher-agent-preset-request-params nil))))
            (setq-local macher-agent-disable-local-tools
                        (and (macher-agent-transmission-state-disable-local-tools state) t))
            (when (and resolved-model (not (assq 'gptel-model flv)))
              (setq-local gptel-model resolved-model))
            (when (and resolved-backend
                       (not (assq 'gptel-backend flv))
                       (not (assq 'gptel--backend-name flv)))
              (setq-local gptel-backend resolved-backend)))
          (when matching-fsm
            (macher-agent--update-fsm-info-from-transmission-state matching-fsm state))
          state)))))

(defun macher-agent-pipe--extract-redirect (state)
  "Route redirected skill text in STATE, merging tools and handling commands."
  (cl-check-type state macher-agent-transmission-state)
  (let ((redirected-skill (macher-agent-transmission-state-redirected-skill state))
        (target-buf (macher-agent-transmission-state-target-buffer state)))
    (when redirected-skill
      (let* ((known (if (and target-buf (buffer-live-p target-buf))
                        (with-current-buffer target-buf (bound-and-true-p gptel--known-presets))
                      (macher-agent-transmission-state-known-presets state)))
             (is-plist (listp redirected-skill))
             (ctx (macher-agent-transmission-state-context state))
             (spec (unless is-plist
                     (macher-agent-lookup-skill-spec
                      redirected-skill ctx target-buf known t)))
             (redirect-state (unless is-plist
                               (if (and target-buf (buffer-live-p target-buf))
                                   (with-current-buffer target-buf
                                     (macher-agent-compose-payload
                                      (list :known-presets known)
                                      (list redirected-skill)))
                                 (macher-agent-compose-payload
                                  (list :known-presets known)
                                  (list redirected-skill)))))
             (redirect-text (if is-plist
                                (plist-get redirected-skill :system)
                              (or (plist-get spec :system) (plist-get redirect-state :system))))
             (redirect-tools (if is-plist
                                 (plist-get redirected-skill :tools)
                               (plist-get redirect-state :tools)))
             (redirect-model (if is-plist
                                 (plist-get redirected-skill :model)
                               (or (plist-get spec :model)
                                   (plist-get redirect-state :model))))
             (redirect-backend (if is-plist
                                   (plist-get redirected-skill :backend)
                                 (or (plist-get spec :backend)
                                     (plist-get redirect-state :backend))))
             (redirect-req-params (if is-plist
                                      (plist-get redirected-skill :request-params)
                                    (or (plist-get spec :request-params)
                                        (plist-get redirect-state :request-params))))
             (redirect-disable-tools (if is-plist
                                         (plist-get redirected-skill :disable-local-tools)
                                       (or (plist-get spec :disable-local-tools)
                                           (plist-get redirect-state :disable-local-tools))))
             (is-command (if is-plist
                             (plist-get redirected-skill :is-command)
                           (plist-get spec :is-command))))
        (when (or redirect-req-params redirect-disable-tools)
          (setf (macher-agent-transmission-state-request-params state) redirect-req-params))
        (when redirect-disable-tools
          (setf (macher-agent-transmission-state-disable-local-tools state) t)
          (setf (macher-agent-transmission-state-tools state) nil))
        (when (or redirect-model redirect-backend)
          (pcase-let ((`(,resolved-backend . ,resolved-model)
                       (macher-agent-resolve-model-and-backend
                        (macher-agent-transmission-state-backend state)
                        (macher-agent-transmission-state-model state)
                        redirect-backend
                        redirect-model)))
            (when resolved-backend
              (setf (macher-agent-transmission-state-backend state) resolved-backend))
            (when resolved-model
              (setf (macher-agent-transmission-state-model state) resolved-model))))
        (when redirect-text
          (if is-command
              (let* ((raw-args (if ctx
                                   (macher-agent-context-prompt ctx)
                                 (let ((ps (macher-agent-prompt-start-pos)))
                                   (string-trim
                                    (buffer-substring-no-properties
                                     (macher-agent--skip-prompt-prefix ps)
                                     (point-max))))))
                     (cmd-name (if is-plist
                                   (symbol-name (or (plist-get redirected-skill :name-sym) redirected-skill))
                                 (symbol-name redirected-skill)))
                     (clean-args (if (and cmd-name raw-args)
                                     (replace-regexp-in-string
                                      (format "\\`[ \t\r\n#*>]*@%s\\b[ \t]*" (regexp-quote cmd-name)) "" raw-args)
                                   raw-args))
                     (interpolated (macher-agent--interpolate-command-body redirect-text clean-args)))
                (setf (macher-agent-transmission-state-redirect-prompt state) interpolated)
                (setf (macher-agent-transmission-state-compiled-prompt state)
                      (macher-agent-transmission-state-base-prompt state)))
            (setf (macher-agent-transmission-state-redirect-prompt state) redirect-text)
            (setf (macher-agent-transmission-state-base-prompt state) redirect-text)
            (setf (macher-agent-transmission-state-compiled-prompt state) redirect-text)))
        (when (and redirect-tools
                   (not (macher-agent-transmission-state-disable-local-tools state)))
          (setf (macher-agent-transmission-state-tools state)
                (append redirect-tools (macher-agent-transmission-state-tools state)))))))
  state)

(defun macher-agent-sync-prompt-transformer (async-fn fsm)
  "Synchronise workspace context, extract prompt, and compose skills for FSM.
Invokes ASYNC-FN when transformation finishes."
  (let* ((temp-buf (current-buffer))
         (active-fsm (macher-agent-get-active-fsm fsm))
         (info (when-let* ((fsm-obj active-fsm)
                           ((fboundp 'gptel-fsm-info)))
                 (ignore-errors (gptel-fsm-info fsm-obj))))
         (orig-buf (or (and info (plist-get info :buffer)) temp-buf))
         (context (or (when active-fsm
                        (macher-agent-gptel-context-from-fsm active-fsm orig-buf))
                      (macher-agent-resolve-context orig-buf)))
         (_ (unless (eq temp-buf orig-buf)
              (when (functionp macher-agent-strip-wire-vars-function)
                (funcall macher-agent-strip-wire-vars-function))))
         (prompt-start
          (let ((base-ps (macher-agent-prompt-start-pos nil orig-buf)))
            (if (and (not (eq temp-buf orig-buf))
                     (buffer-live-p orig-buf)
                     (functionp macher-agent-last-committed-pos-function))
                (let* ((pm (and (macher-agent-plist-p info) (plist-get info :position)))
                       (s-end (if (and (markerp pm) (eq (marker-buffer pm) orig-buf))
                                  (marker-position pm)
                                (with-current-buffer orig-buf (point-max))))
                       (committed-end (funcall macher-agent-last-committed-pos-function
                                               orig-buf s-end)))
                  (if committed-end
                      (let* ((o-beg (with-current-buffer orig-buf
                                      (macher-agent-prompt-start-pos s-end)))
                             (o-tail (with-current-buffer orig-buf
                                       (let ((b (max (point-min) (min (point-max) o-beg)))
                                             (e (max (point-min) (min (point-max) s-end))))
                                         (and (<= b e) (buffer-substring-no-properties b e)))))
                             (t-str (buffer-substring-no-properties (point-min) (point-max))))
                        (if (and o-tail (string-suffix-p o-tail t-str))
                            (max base-ps (- (point-max) (length o-tail)))
                          base-ps))
                    base-ps))
              base-ps)))
         (prompt-start-marker (copy-marker prompt-start nil)))

    (when (buffer-live-p orig-buf)
      (with-current-buffer orig-buf
        (setq-local macher-agent-turn-submission-delivered nil)
        (when active-fsm
          (setq-local macher-agent-active-fsm active-fsm))
        (when context
          (macher-agent--transformer-sync-context orig-buf context)
          (when (macher-agent-valid-context-p context)
            (unless (local-variable-p 'gptel--known-presets orig-buf)
              (setq-local gptel--known-presets
                          (copy-alist (bound-and-true-p gptel--known-presets))))
            (unless (local-variable-p 'gptel-directives orig-buf)
              (setq-local gptel-directives
                          (copy-alist (bound-and-true-p gptel-directives))))
            (unless (local-variable-p 'gptel--known-tools orig-buf)
              (setq-local gptel--known-tools
                          (copy-tree (bound-and-true-p gptel--known-tools))))
            (ignore-errors (macher-agent-initialize-skills-if-stale context)))
          (with-current-buffer temp-buf
            (save-excursion
              (goto-char (point-max))
              (when (re-search-backward
                     "^[ \t]*<!--+[ \t]*macher-agent-gptel-bounds:.*--+>[ \t]*$\n?"
                     nil t)
                (delete-region (match-beginning 0) (match-end 0)))))
          (let ((raw-prompt (with-current-buffer temp-buf
                              (string-trim
                               (buffer-substring-no-properties
                                (macher-agent--skip-prompt-prefix (marker-position prompt-start-marker))
                                (point-max))))))
            (unless (string-empty-p raw-prompt)
              (setf (macher-agent-context-prompt context) raw-prompt)))
          (when-let* ((info-prompt (and info (plist-get info :prompt))))
            (let ((clean-info (replace-regexp-in-string "\\`[#>*[:space:]]+" "" (string-trim info-prompt))))
              (unless (string-empty-p clean-info)
                (setf (macher-agent-context-prompt context) clean-info)))))))

    (when (and active-fsm context)
      (macher-agent-set-fsm-info active-fsm
                                 (plist-put (gptel-fsm-info active-fsm) :macher-agent-context context)))

    (run-hook-with-args 'macher-agent-pre-prompt-compile-hook
                        active-fsm temp-buf orig-buf info)

    (let* ((cur-info (if (and active-fsm (fboundp 'gptel-fsm-info))
                         (ignore-errors (gptel-fsm-info active-fsm))
                       info))
           (unit (when (buffer-live-p orig-buf)
                   (macher-agent-unit-ensure orig-buf)))
           (is-wire-push (and (macher-agent-plist-p cur-info)
                              (plist-get cur-info :macher-agent-wire-push-turn)))
           (had-stale-server-params
            (when (buffer-live-p orig-buf)
              (or (buffer-local-value 'macher-agent-disable-local-tools orig-buf)
                  (macher-agent--stale-server-tool-request-params-p
                   (buffer-local-value 'gptel--request-params orig-buf)
                   context orig-buf))))
           (buffer-presets (macher-agent--reconcile-diverged-presets orig-buf context))
           (known (when (buffer-live-p orig-buf)
                    (buffer-local-value 'gptel--known-presets orig-buf)))
           (extraction (if is-wire-push
                           (cons nil nil)
                         (macher-agent-extract-inline-skills
                          (marker-position prompt-start-marker) orig-buf)))
           (extracted-inline (car extraction))
           (callback-inline (macher-agent-unit-in-flight-inline-skills unit))
           (inline-skills (if is-wire-push
                              callback-inline
                            (delete-dups (append extracted-inline callback-inline nil))))
           (inline-preset-used (if extracted-inline (cdr extraction) nil))
           (transmission-skills (macher-agent--transformer-resolve-skills
                                 buffer-presets inline-skills known context orig-buf))
           (redirected-skill (macher-agent--transformer-detect-redirect
                              inline-preset-used inline-skills known context))
           (state (macher-agent--compile-transmission-payload
                   orig-buf buffer-presets transmission-skills redirected-skill context))
           (normalized-tools
            (unless (macher-agent-transmission-state-disable-local-tools state)
              (if (buffer-live-p orig-buf)
                  (with-current-buffer orig-buf
                    (macher-agent-normalize-tools (macher-agent-transmission-state-tools state)))
                (macher-agent-normalize-tools (macher-agent-transmission-state-tools state)))))
           (payload (list :model (macher-agent-transmission-state-model state)
                          :backend (or (macher-agent-transmission-state-backend state)
                                       (when (buffer-live-p orig-buf) (buffer-local-value 'gptel-backend orig-buf)))
                          :temperature (macher-agent-transmission-state-temperature state)
                          :max-tokens (macher-agent-transmission-state-max-tokens state)
                          :request-params (macher-agent-transmission-state-request-params state)
                          :disable-local-tools (macher-agent-transmission-state-disable-local-tools state)
                          :tools normalized-tools)))

      (setf (macher-agent-transmission-state-tools state) normalized-tools)
      (macher-agent-apply-payload-locally payload)
      (cond
       ((and (macher-agent-transmission-state-disable-local-tools state)
             (not (eq temp-buf orig-buf)))
        (setq-local gptel-use-tools nil))
       ((and (not (macher-agent-transmission-state-disable-local-tools state))
             (macher-agent-transmission-state-tools state)
             (not (eq temp-buf orig-buf))
             (null gptel-use-tools)
             had-stale-server-params)
        (setq-local gptel-use-tools (default-value 'gptel-use-tools))))

      (when-let* ((compiled (macher-agent-transmission-state-compiled-prompt state)))
        (setq-local gptel-system-prompt compiled))

      (when active-fsm
        (let ((inf (copy-sequence (gptel-fsm-info active-fsm))))
          (setq inf (plist-put inf :inline-skills inline-skills))
          (setq inf (plist-put inf :redirected-skill redirected-skill))
          (macher-agent-set-fsm-info active-fsm inf)
          (setf (gptel-fsm-info active-fsm) inf))
        (macher-agent--update-fsm-info-from-transmission-state active-fsm state))

      (when-let* ((redirect-text (macher-agent-transmission-state-redirect-prompt state)))
        (let ((replace-from (macher-agent--skip-prompt-prefix (marker-position prompt-start-marker))))
          (delete-region replace-from (point-max))
          (goto-char replace-from)
          (insert redirect-text))
        (when active-fsm
          (when (fboundp 'gptel-fsm-prompt)
            (with-no-warnings (setf (gptel-fsm-prompt active-fsm) redirect-text)))
          (macher-agent-set-fsm-info active-fsm
                                     (plist-put (gptel-fsm-info active-fsm) :prompt redirect-text))))

      (run-hook-with-args 'macher-agent-prepare-wire-prompt-hook
                          active-fsm temp-buf orig-buf state payload prompt-start-marker)
      (set-marker prompt-start-marker nil)

      (when (and (macher-agent-transmission-state-disable-local-tools state)
                 (not (eq temp-buf orig-buf)))
        (macher-agent--flatten-prompt-tool-regions))

      (unless (eq temp-buf orig-buf)
        (setq-local gptel--known-presets nil)))

    (when-let* ((fn async-fn)
                ((functionp fn)))
      (funcall fn))
    (when active-fsm
      (run-hook-with-args 'macher-agent-post-prompt-transform-hook active-fsm))))

;;; Transmission Execution

(defun macher-agent--submission-task-id (submission)
  "Extract `:task-id' from staged or delivered SUBMISSION record, or nil."
  (cond
   ((macher-agent-plist-p submission)
    (or (plist-get submission :task-id)
        (when-let* ((payload (plist-get submission :a2a-payload))
                    ((macher-agent-transit-payload-p payload)))
          (macher-agent-transit-payload-task-id payload))))
   ((stringp submission) submission)
   ((and (symbolp submission) (not (memq submission '(nil t))))
    submission)
   (t nil)))

(defun macher-agent--submission-matches-expected-p (submission expected-task-id)
  "Return non-nil when SUBMISSION belongs to EXPECTED-TASK-ID."
  (when submission
    (let ((sub-id (macher-agent--submission-task-id submission)))
      (or (null expected-task-id)
          (null sub-id)
          (equal sub-id expected-task-id)))))

(defun macher-agent--collect-reasoning-block-ranges (beg end)
  "Return sorted `(START . END)' reasoning block intervals within BEG..END."
  (let ((ranges nil)
        (case-fold-search t))
    (save-excursion
      (goto-char beg)
      (while (< (point) end)
        (cond
         ((looking-at "^[ \t]*```[ \t]*reasoning\\b")
          (let ((rbeg (match-beginning 0)))
            (forward-line 1)
            (if (re-search-forward "^[ \t]*```[ \t]*$" end t)
                (progn
                  (forward-line 1)
                  (push (cons rbeg (min end (point))) ranges))
              (push (cons rbeg end) ranges)
              (goto-char end))))
         ((looking-at "^[ \t]*#\\+begin_reasoning\\b")
          (let ((rbeg (match-beginning 0)))
            (forward-line 1)
            (if (re-search-forward "^[ \t]*#\\+end_reasoning\\b" end t)
                (progn
                  (forward-line 1)
                  (push (cons rbeg (min end (point))) ranges))
              (push (cons rbeg end) ranges)
              (goto-char end))))
         (t
          (forward-line 1)))))
    (nreverse ranges)))

(defun macher-agent-extract-turn-response-text (&optional beg end)
  "Extract assistant response text between BEG and END, skipping ignored blocks.
Also excludes fenced Markdown and Org reasoning blocks even when
`gptel-include-reasoning' paints their body with `'response'."
  (let* ((has-bounds (and (integer-or-marker-p beg)
                          (integer-or-marker-p end)
                          (< beg end)))
         (b (if has-bounds (max (point-min) (min (point-max) beg)) (point-min)))
         (e (if has-bounds (max (point-min) (min (point-max) end)) (point-max)))
         (skip-ranges (macher-agent--collect-reasoning-block-ranges b e))
         (response-parts nil)
         (non-ignored-parts nil)
         (pos b))
    (while (< pos e)
      (while (and skip-ranges (<= (cdar skip-ranges) pos))
        (setq skip-ranges (cdr skip-ranges)))
      (if (and skip-ranges (>= pos (caar skip-ranges)))
          (setq pos (min e (cdar skip-ranges)))
        (let* ((limit (if skip-ranges (min e (caar skip-ranges)) e))
               (prop (get-char-property pos 'gptel))
               (next (min limit (next-single-property-change pos 'gptel nil limit)))
               (chunk (buffer-substring-no-properties pos next)))
          (when (eq prop 'response)
            (push chunk response-parts))
          (unless (or (eq prop 'ignore)
                      (and (consp prop) (eq (car prop) 'reasoning)))
            (push chunk non-ignored-parts))
          (setq pos next))))
    (string-trim
     (if response-parts
         (apply #'concat (nreverse response-parts))
       (apply #'concat (nreverse non-ignored-parts))))))

(defun macher-agent-make-transmit-response-hook (on-error &optional on-success expected-task-id)
  "Build response hook invoking ON-ERROR or ON-SUCCESS on turn completion.
Skips ON-SUCCESS while a routing frame awaits `submit_task_result'.
When EXPECTED-TASK-ID is non-nil or routing is active at hook creation,
scope submission and error checks to that task ID."
  (cl-check-type on-error function)
  (let ((hook-fn nil)
        (recovery-attempted nil)
        (had-routing (or (bound-and-true-p macher-agent-routing-stack)
                         (bound-and-true-p macher-agent-current-task-id)))
        (expected-task-id
         (or expected-task-id
             (plist-get (car-safe (bound-and-true-p macher-agent-routing-stack)) :task-id)
             (bound-and-true-p macher-agent-current-task-id))))
    (setq
     hook-fn
     (lambda (beg end)
       (let* ((res (string-trim (buffer-substring-no-properties (point-min) (point-max))))
              (fsm (macher-agent-get-active-fsm))
              (fsm-state (and fsm (fboundp 'gptel-fsm-state) (ignore-errors (gptel-fsm-state fsm))))
              (info (and fsm (fboundp 'gptel-fsm-info) (ignore-errors (gptel-fsm-info fsm))))
              (err-data (and info (plist-get info :error)))
              (tool-calls (and info (plist-get info :tool-use)))
              (disable-local-tools
               (or (and info (plist-get info :disable-local-tools))
                   (bound-and-true-p macher-agent-disable-local-tools)))
              (routing-stack (bound-and-true-p macher-agent-routing-stack))
              (top-task-id (or (plist-get (car-safe routing-stack) :task-id)
                               (bound-and-true-p macher-agent-current-task-id)))
              (has-routing (or routing-stack
                               (bound-and-true-p macher-agent-current-task-id)))
              (staged (bound-and-true-p macher-agent-staged-submission))
              (delivered (bound-and-true-p macher-agent-turn-submission-delivered))
              (unit (macher-agent-unit-ensure (current-buffer)))
              (unit-state (macher-agent-unit-state unit))
              (finished (memq unit-state '(idle disposed)))
              (parking (macher-agent-unit-has-async-pending-p unit))
              (staged-matches
               (macher-agent--submission-matches-expected-p staged expected-task-id))
              (delivered-matches
               (macher-agent--submission-matches-expected-p delivered expected-task-id))
              (other-submission-active
               (or (and staged (not staged-matches))
                   (and delivered (not delivered-matches))))
              (other-task-on-top
               (and expected-task-id
                    top-task-id
                    (not (equal expected-task-id top-task-id))))
              (expected-frame-gone
               (and had-routing
                    expected-task-id
                    (not (equal expected-task-id
                                (bound-and-true-p macher-agent-current-task-id)))
                    (not (cl-some (lambda (frame)
                                    (equal (plist-get frame :task-id) expected-task-id))
                                  routing-stack)))))
         (cond
          ((and (eq fsm-state 'ABRT) (not other-task-on-top))
           (setq-local macher-agent-submit-recovery-pending nil)
           (setq-local macher-agent-staged-submission nil)
           (remove-hook 'gptel-post-response-functions hook-fn t)
           (funcall on-error "Aborted."))
          ((and (or err-data (eq fsm-state 'ERRS)) (not other-task-on-top))
           (setq-local macher-agent-submit-recovery-pending nil)
           (setq-local macher-agent-staged-submission nil)
           (remove-hook 'gptel-post-response-functions hook-fn t)
           (let ((err-msg (cond
                           ((stringp err-data) err-data)
                           ((macher-agent-plist-p err-data)
                            (or (plist-get err-data :message)
                                (format "%s" err-data)))
                           (err-data (format "%s" err-data))
                           (t "Provider error."))))
             (funcall on-error err-msg)))
          (expected-frame-gone
           (unless other-task-on-top
             (setq-local macher-agent-submit-recovery-pending nil))
           (remove-hook 'gptel-post-response-functions hook-fn t))
          ((or staged-matches
               delivered-matches
               (and finished (not other-task-on-top) (not other-submission-active)))
           (setq-local macher-agent-submit-recovery-pending nil)
           (remove-hook 'gptel-post-response-functions hook-fn t))
          ((or other-submission-active other-task-on-top)
           nil)
          ;; Unit is parking awaiting detached CLI or child batch; keep hook for push wake!
          ((and parking (not tool-calls))
           nil)
          ((string-empty-p res)
           (setq-local macher-agent-submit-recovery-pending nil)
           (remove-hook 'gptel-post-response-functions hook-fn t)
           (funcall on-error "Buffer stopped silently or returned empty."))
          ((and (not has-routing)
                (not tool-calls))
           (setq-local macher-agent-submit-recovery-pending nil)
           (setq-local macher-agent-turn-submission-delivered t)
           (macher-agent-unit-set-state (current-buffer) 'idle)
           (remove-hook 'gptel-post-response-functions hook-fn t)
           (when (functionp on-success)
             (funcall on-success res)))
          ((and has-routing
                (not tool-calls)
                (not finished))
           (if disable-local-tools
               (let ((turn-res (macher-agent-extract-turn-response-text beg end)))
                 (setq-local macher-agent-submit-recovery-pending nil)
                 (remove-hook 'gptel-post-response-functions hook-fn t)
                 (if (string-empty-p turn-res)
                     (funcall on-error "Buffer stopped silently or returned empty.")
                   (when (functionp macher-agent-direct-task-submit-function)
                     (funcall macher-agent-direct-task-submit-function
                              (current-buffer)
                              turn-res
                              expected-task-id
                              (bound-and-true-p macher-agent-persistent-context)))))
             (if (not recovery-attempted)
                 (progn
                   (setq recovery-attempted t)
                   (setq-local macher-agent-submit-recovery-pending t)
                   (save-excursion
                     (goto-char (point-max))
                     (let* ((raw-prefix (or (and (boundp 'gptel-prompt-prefix-alist)
                                                 (alist-get major-mode gptel-prompt-prefix-alist))
                                            (when (fboundp 'gptel-prompt-prefix-string)
                                              (ignore-errors (gptel-prompt-prefix-string)))
                                            ""))
                            (prefix (if (stringp raw-prefix) raw-prefix ""))
                            (formatted-prefix
                             (cond
                              ((string-empty-p prefix) "")
                              ((string-match-p "[ \t\r\n]\\'" prefix) prefix)
                              (t (concat prefix " "))))
                            (sep (cond
                                  ((bobp) "")
                                  ((looking-back "\n\n" (max (point-min) (- (point) 2))) "")
                                  ((looking-back "\n" (max (point-min) (- (point) 1))) "\n")
                                  (t "\n\n")))
                            (msg-body "CRITICAL: You must submit your final answer using the `submit_task_result` tool. Do not reply with plain text. Call `submit_task_result` now.")
                            (msg-text (concat sep formatted-prefix msg-body))
                            (ins-beg (point)))
                       (insert msg-text)
                       (remove-text-properties ins-beg (point) '(gptel nil front-sticky nil))))
                   (goto-char (point-max))
                   (condition-case send-err
                       (gptel-send)
                     (error
                      (setq-local macher-agent-submit-recovery-pending nil)
                      (remove-hook 'gptel-post-response-functions hook-fn t)
                      (funcall on-error (error-message-string send-err)))))
               (setq-local macher-agent-submit-recovery-pending nil)
               (remove-hook 'gptel-post-response-functions hook-fn t)
               (funcall on-error "Agent halted without invoking submit_task_result."))))))))
    hook-fn))

(defun macher-agent-gptel-transmit (task-context callbacks)
  "Transmit request for TASK-CONTEXT using CALLBACKS plist."
  (let* ((target-buffer (macher-agent-task-context-target-buffer task-context))
         (sys-msg (macher-agent-task-context-system-message task-context))
         (ctx-task-id (macher-agent-task-context-task-id task-context))
         (on-error (plist-get callbacks :on-error))
         (on-success (plist-get callbacks :on-success)))
    (with-current-buffer target-buffer
      (let ((expected-task-id
             (or ctx-task-id
                 (plist-get (car-safe (bound-and-true-p macher-agent-routing-stack)) :task-id)
                 (bound-and-true-p macher-agent-current-task-id))))
        (setq-local macher-agent-turn-submission-delivered nil)
        (when sys-msg
          (setq-local gptel-system-prompt sys-msg))
        (when (functionp on-error)
          (add-hook 'gptel-post-response-functions
                    (macher-agent-make-transmit-response-hook
                     on-error on-success expected-task-id)
                    nil t))
        (goto-char (point-max))
        (gptel-send)))))

;;; Media Injection

(defvar macher-agent--in-media-injection nil
  "Track whether media injection is currently in progress.")

(defun macher-agent-gptel--fsm-target-buffer (fsm)
  "Extract target buffer from FSM safely."
  (when fsm
    (let* ((info (ignore-errors (macher-agent-extract-fsm-info fsm))))
      (when (macher-agent-plist-p info)
        (or (plist-get info :origin-buffer)
            (plist-get info :buffer))))))

(defun macher-agent-gptel-context-from-fsm (fsm &optional target-buf)
  "Extract agent context from FSM, falling back to TARGET-BUF."
  (if (macher-agent-context-p fsm)
      fsm
    (or (macher-agent-resolve-context fsm)
        (macher-agent-resolve-context (or target-buf (macher-agent-gptel--fsm-target-buffer fsm) (current-buffer))))))

(defun macher-agent--perform-pending-media-injection (fsm)
  "Inject base64 media directly into FSM payload."
  (let* ((info (ignore-errors (gptel-fsm-info fsm)))
         (ctx (when (macher-agent-plist-p info)
                (or (plist-get info :macher-agent-context)
                    (plist-get info :context))))
         (media (when ctx
                  (if (macher-agent-context-p ctx)
                      (or (macher-agent-context-media-queue ctx)
                          (plist-get (macher-agent-context-plugins ctx) :pending-media))
                    (when (macher-agent-plist-p ctx)
                      (or (plist-get ctx :media-queue)
                          (plist-get ctx :pending-media)))))))
    (when media
      (unless (or (stringp media) (consp media))
        (error "SECURITY ERROR: Media injection strictly requires a base64 encoded string or media descriptor"))
      (let* ((backend (plist-get info :backend))
             (data (plist-get info :data))
             (msg-text "Tool execution complete. Here is the requested visual data:")
             (parsed-list (when (fboundp 'gptel--parse-list)
                            (gptel--parse-list backend (list msg-text))))
             (msg-plist (if parsed-list
                            (car parsed-list)
                          (list :role "user" :content msg-text)))
             (prompts (list msg-plist))
             (media-spec (if (consp media) media (list media :mime "image/png")))
             (gptel-context (list media-spec)))
        (when (and backend (fboundp 'gptel--inject-media))
          (cl-letf (((symbol-function 'gptel--base64-encode)
                     (lambda (file)
                       (if (and (stringp file) (or (> (length file) 1000) (not (file-exists-p file))))
                           file
                         (with-temp-buffer
                           (insert-file-contents-literally file)
                           (base64-encode-region (point-min) (point-max) :no-line-break)
                           (buffer-string))))))
            (gptel--inject-media backend prompts)))
        (when (and backend data (fboundp 'gptel--inject-prompt))
          (gptel--inject-prompt backend data (car prompts))))
      (when (macher-agent-context-p ctx)
        (setf (macher-agent-context-media-queue ctx) nil)
        (when-let* ((plugins (macher-agent-context-plugins ctx)))
          (setf (macher-agent-context-plugins ctx)
                (plist-put (copy-sequence plugins) :pending-media nil)))))))

(defun macher-agent--inject-media-fsm-logic (fsm)
  "Inject pending tool media into FSM payload when entering WAIT state."
  (unless macher-agent--in-media-injection
    (macher-agent--perform-pending-media-injection fsm)))

;;; Tool Scope Enforcement and Buffer Setup

(defvar macher-agent-extra-authorised-tools nil
  "Dynamic list of extra `gptel-tool' structs authorised during dispatch.
Plugins such as sandboxed executors may let-bind this around inner tool
dispatch when declared FSM tools are collapsed to a gateway tool.")

(defun macher-agent-enforce-tool-scope (tool &optional fsm &rest _args)
  "Enforce that TOOL is within the authorised scope of FSM."
  (let* ((canonical-name (macher-agent-canonical-tool-name tool))
         (fsm-obj (macher-agent-get-active-fsm fsm))
         (info (when fsm-obj (ignore-errors (gptel-fsm-info fsm-obj))))
         (fsm-tools (or (when info (plist-get info :tools))
                        (bound-and-true-p gptel-tools)))
         (authorised-names (mapcar #'macher-agent-canonical-tool-name
                                   (append fsm-tools macher-agent-extra-authorised-tools))))
    (unless (and canonical-name (member canonical-name authorised-names))
      (list
       :block (format "ERROR: Tool '%s' is not accessible in this context or is no longer available. Please select another tool or approach."
                      (or canonical-name tool))))))

(defun macher-agent-log-gptel-pre-tool (tool &optional fsm &rest args)
  "Log pre-tool call intent for TOOL, FSM, and ARGS to audit log."
  (let ((context (or (when fsm (macher-agent-gptel-context-from-fsm fsm))
                     (macher-agent-resolve-context)))
        (tool-name (macher-agent-canonical-tool-name tool))
        (tool-args (if (and (macher-agent-plist-p tool) (plist-member tool :args))
                       (plist-get tool :args)
                     args)))
    (when context
      (macher-agent-log-tool-intent context "gptel-tool" tool-name tool-args))))

(defun macher-agent--missing-resolvable-tool-p (saved-names)
  "Return non-nil when any SAVED-NAMES tool is resolvable but not active.
Checks whether a resolvable tool is absent from `gptel-tools'."
  (when (and (listp saved-names) saved-names (fboundp 'gptel-get-tool))
    (let ((active-names
           (delq nil (mapcar #'macher-agent-canonical-tool-name
                             (bound-and-true-p gptel-tools)))))
      (cl-some
       (lambda (tname)
         (when-let* ((resolved (ignore-errors (gptel-get-tool tname))))
           (let ((tools (if (and (listp resolved)
                                 (not (macher-agent-plist-p resolved)))
                            resolved
                          (list resolved))))
             (cl-some
              (lambda (tl)
                (when-let* ((cname (macher-agent-canonical-tool-name tl)))
                  (not (member cname active-names))))
              tools))))
       saved-names))))

(defun macher-agent--needs-preset-reconcile-p ()
  "Return non-nil when file-backed buffer metadata needs re-restoration."
  (when (buffer-file-name)
    (let* ((flv (bound-and-true-p file-local-variables-alist))
           (has-file-meta
            (or (assq 'gptel--preset flv)
                (assq 'gptel--bounds flv)
                (assq 'gptel--tool-names flv)
                (assq 'gptel--backend-name flv)
                (and (derived-mode-p 'org-mode)
                     (fboundp 'org-entry-get)
                     (or (org-entry-get (point-min) "GPTEL_PRESET" 'selective)
                         (org-entry-get (point-min) "GPTEL_BOUNDS" 'selective)
                         (org-entry-get (point-min) "GPTEL_TOOLS" 'selective)))))
           (preset-sym (bound-and-true-p gptel--preset))
           (full-spec (when preset-sym
                        (macher-agent-lookup-skill-spec preset-sym nil (current-buffer))))
           (preset-spec (and preset-sym
                             (not (plist-get full-spec :is-command))
                             (fboundp 'gptel-get-preset)
                             (ignore-errors (gptel-get-preset preset-sym))))
           (parsed-sys (car-safe (gptel--parse-directive gptel-system-prompt))))
      (and has-file-meta
           (or (and preset-spec
                    (not (assq 'gptel-system-prompt flv))
                    (fboundp 'gptel--preset-mismatch-value)
                    (gptel--preset-mismatch-value preset-spec :system parsed-sys))
               (and (derived-mode-p 'org-mode)
                    (null preset-sym)
                    (fboundp 'org-entry-get)
                    (when-let* ((raw-org-preset
                                 (org-entry-get (point-min) "GPTEL_PRESET" 'selective))
                                (trimmed (string-trim raw-org-preset))
                                ((not (string-empty-p trimmed)))
                                (org-preset-sym (macher-agent-normalise-preset-name trimmed))
                                (org-full-spec (macher-agent-lookup-skill-spec
                                                org-preset-sym nil (current-buffer))))
                      (and (not (plist-get org-full-spec :is-command))
                           (fboundp 'gptel-get-preset)
                           (ignore-errors (gptel-get-preset org-preset-sym)))))
               (and (derived-mode-p 'org-mode)
                    (fboundp 'org-entry-get)
                    (when-let* ((org-tools (org-entry-get (point-min) "GPTEL_TOOLS" 'selective)))
                      (macher-agent--missing-resolvable-tool-p (split-string org-tools))))
               (and (bound-and-true-p gptel--tool-names)
                    (macher-agent--missing-resolvable-tool-p gptel--tool-names))
               (cl-some (lambda (cell)
                          (not (equal (and (boundp (car cell)) (symbol-value (car cell)))
                                      (cdr cell))))
                        (macher-agent--flv-overrides)))))))

(defun macher-agent--mark-response-rear-nonsticky (beg end)
  "Mark `gptel' text properties in BEG..END rear-nonsticky.
Runs on `gptel-post-response-functions' after completed, errored, or
aborted turns so newly typed user text never inherits `gptel' state."
  (when (and (integer-or-marker-p beg)
             (integer-or-marker-p end)
             (< beg end))
    (let ((b (max (point-min) (min (point-max) beg)))
          (e (max (point-min) (min (point-max) end))))
      (when (< b e)
        (with-silent-modifications
          (let ((p b))
            (while (< p e)
              (let ((gp (get-text-property p 'gptel))
                    (nx (next-single-property-change p 'gptel nil e)))
                (when gp
                  (put-text-property p nx 'rear-nonsticky '(gptel)))
                (setq p nx)))))))))

(defun macher-agent--install-gptel-save-hooks ()
  "Register buffer-local save and prompt-transform hooks for Macher Agent."
  (add-hook 'gptel-save-state-hook #'macher-agent-prepare-local-vars-before-save -50 t)
  (add-hook 'gptel-save-state-hook #'macher-agent-sync-preset-before-save nil t)
  (add-hook 'gptel-post-response-functions #'macher-agent--mark-response-rear-nonsticky nil t)
  (add-hook 'before-save-hook #'macher-agent-externalize-oversized-gptel-bounds 85 t)
  (add-hook 'before-save-hook #'macher-agent-persist-missing-preset-tools 90 t)
  (remove-hook 'gptel-prompt-transform-functions #'macher-agent-sync-prompt-transformer t)
  (add-hook 'gptel-prompt-transform-functions #'macher-agent-sync-prompt-transformer nil t))

(defun macher-agent-teardown-gptel-buffer ()
  "Remove buffer-local `gptel' hooks installed by Macher Agent."
  (remove-hook 'gptel-save-state-hook #'macher-agent-prepare-local-vars-before-save t)
  (remove-hook 'gptel-save-state-hook #'macher-agent-sync-preset-before-save t)
  (remove-hook 'gptel-post-response-functions #'macher-agent--mark-response-rear-nonsticky t)
  (remove-hook 'before-save-hook #'macher-agent-externalize-oversized-gptel-bounds t)
  (remove-hook 'before-save-hook #'macher-agent-persist-missing-preset-tools t)
  (remove-hook 'gptel-prompt-transform-functions #'macher-agent-sync-prompt-transformer t)
  (dolist (transformer macher-agent-prompt-transformers)
    (remove-hook 'gptel-prompt-transform-functions transformer t))
  (remove-hook 'gptel-pre-tool-call-functions #'macher-agent-enforce-tool-scope t))

(defun macher-agent-setup-gptel-buffer ()
  "Set up a gptel buffer with macher-agent capabilities."
  (setq-local macher-agent-active-fsm nil)
  (macher-agent-reconcile-restored-buffer)
  (dolist (transformer (reverse macher-agent-prompt-transformers))
    (remove-hook 'gptel-prompt-transform-functions transformer t)
    (add-hook 'gptel-prompt-transform-functions transformer nil t))
  (macher-agent--install-gptel-save-hooks)
  (add-hook 'gptel-pre-tool-call-functions #'macher-agent-enforce-tool-scope nil t))

(defun macher-agent-init-workspace-state (workspace-root)
  "Initialise the workspace state and active context for WORKSPACE-ROOT."
  (unless (bound-and-true-p macher-agent-is-workspace)
    (setq-local macher-agent-is-workspace t)
    (setq-local macher-agent-active-fsm nil)
    (macher-agent-unit-set-lifecycle (current-buffer) 'session)
    (macher-agent-unit-set-state (current-buffer) 'idle)
    (let* ((expanded (file-truename (expand-file-name workspace-root)))
           (existing (bound-and-true-p macher-agent-persistent-context))
           (workspace (or (and existing (macher-agent-context-workspace existing))
                          (macher-agent-make-workspace :project-root expanded)))
           (canonical-context
            (or existing
                (macher-agent-make-context
                 :project-root expanded
                 :origin-buffer (current-buffer)
                 :tools (make-hash-table :test 'equal)
                 :plugins (list :workspace workspace))))
           (buffer-context (when canonical-context
                             (macher-agent-clone-context canonical-context))))
      (when buffer-context
        (setf (macher-agent-context-owner-buffer buffer-context) (current-buffer))
        (setf (macher-agent-context-origin-buffer buffer-context) (current-buffer))
        (macher-agent-register-active-workspace-root expanded buffer-context)
        (macher-agent-inject-context-state buffer-context))
      (macher-agent--install-gptel-save-hooks)
      (when buffer-context
        (macher-agent-refresh-skills-and-tools buffer-context)))))

(defun macher-agent-gptel-mode-setup ()
  "Initialise agent defaults for gptel buffers inside a workspace."
  (let ((is-workspace
         (and default-directory
              (or (bound-and-true-p macher-agent-is-workspace)
                  (and (fboundp 'project-current)
                       (project-current nil default-directory))
                  (and (fboundp 'vc-root-dir)
                       (let ((default-directory default-directory))
                         (vc-root-dir)))))))
    (unless is-workspace
      (if (not (and default-directory (file-directory-p default-directory)))
          (progn
            (macher-agent-teardown-gptel-buffer)
            (user-error "Macher-Agent: Directory '%s' is not in a recognised project workspace" default-directory))
        (condition-case err
            (setq is-workspace (macher-agent-ensure-git-root default-directory))
          (error
           (macher-agent-teardown-gptel-buffer)
           (user-error "%s" (error-message-string err))))))
    (make-local-variable 'gptel--preset)
    (make-local-variable 'gptel-tools)
    (make-local-variable 'gptel-model)
    (make-local-variable 'gptel-backend)
    (make-local-variable 'gptel-system-prompt)
    (make-local-variable 'gptel-temperature)
    (make-local-variable 'gptel-max-tokens)
    (make-local-variable 'gptel--tool-names)
    (make-local-variable 'gptel--backend-name)
    (setq-local gptel--set-buffer-locally t)
    (macher-agent-init-workspace-state
     (file-name-as-directory (macher-agent-root default-directory)))
    t))

(defun macher-agent-branch-chat (new-name)
  "Clone current chat buffer into NEW-NAME, inheriting agent state."
  (interactive "sNew branch name: ")
  (let* ((parent-buf (current-buffer))
         (parent-mode major-mode)
         (content (buffer-string))
         (active-backend gptel-backend)
         (active-model gptel-model)
         (active-sys gptel-system-prompt)
         (active-preset (bound-and-true-p gptel--preset))
         (active-skill (bound-and-true-p macher-agent-active-skill-sym))
         (parent-ctx (macher-agent-resolve-context parent-buf)))
    (with-current-buffer (generate-new-buffer new-name)
      (funcall parent-mode)
      (gptel-mode)
      (insert content)
      (when active-backend (setq-local gptel-backend active-backend))
      (when active-model (setq-local gptel-model active-model))
      (when active-sys (setq-local gptel-system-prompt active-sys))
      (when active-preset (setq-local gptel--preset active-preset))
      (when active-skill (setq-local macher-agent-active-skill-sym active-skill))
      (when parent-ctx
        (let ((cloned (macher-agent-clone-context parent-ctx)))
          (setf (macher-agent-context-owner-buffer cloned) (current-buffer))
          (setf (macher-agent-context-parent-buffer cloned) parent-buf)
          (setq-local macher-agent-persistent-context cloned)))
      (setq-local macher-agent-presets (with-current-buffer parent-buf macher-agent-presets))
      (setq-local gptel-tools (with-current-buffer parent-buf gptel-tools))
      (when (local-variable-p 'gptel-include-reasoning parent-buf)
        (setq-local gptel-include-reasoning
                    (buffer-local-value 'gptel-include-reasoning parent-buf)))
      (when (local-variable-p 'gptel-include-tool-results parent-buf)
        (setq-local gptel-include-tool-results
                    (buffer-local-value 'gptel-include-tool-results parent-buf)))
      (when (or (buffer-local-value 'macher-agent-is-workspace parent-buf)
                (and (boundp 'macher-agent-mode)
                     (buffer-local-value 'macher-agent-mode parent-buf)))
        (setq-local macher-agent-is-workspace t)
        (macher-agent-setup-gptel-buffer))
      (run-hook-with-args 'macher-agent-branch-chat-hook parent-buf (current-buffer))
      (switch-to-buffer (current-buffer)))))

(defun macher-agent-clear-context ()
  "Clear the persistent context for the current sub-agent buffer."
  (interactive)
  (if (not (bound-and-true-p macher-agent-persistent-context))
      (message "Macher-Agent: No persistent context to clear in buffer '%s'." (buffer-name))
    (let* ((raw-ws (macher-agent-context-workspace macher-agent-persistent-context))
           (ws (if (stringp raw-ws) (cons 'agent raw-ws) raw-ws))
           (root (or (macher-agent-context-project-root macher-agent-persistent-context)
                     default-directory))
           (fresh-ctx (when ws
                        (macher-agent-make-context
                         :project-root (expand-file-name root)
                         :origin-buffer (current-buffer)
                         :tools (make-hash-table :test 'equal)
                         :plugins (list :workspace ws)))))
      (when fresh-ctx
        (setf (macher-agent-context-owner-buffer fresh-ctx) (current-buffer)))
      (setq-local macher-agent-persistent-context fresh-ctx)
      (when (and (bound-and-true-p macher-agent-active-fsm)
                 (fboundp 'gptel-fsm-info))
        (let ((inf (gptel-fsm-info macher-agent-active-fsm)))
          (when (macher-agent-plist-p inf)
            (setq inf (plist-put inf :macher-agent-context fresh-ctx))
            (macher-agent-set-fsm-info macher-agent-active-fsm inf))))
      (message "Macher-Agent: Workspace context successfully cleared. Agent reset to physical baseline."))))

(defun macher-agent-send (&rest args)
  "Trigger transmission in current buffer using `gptel-send' with ARGS."
  (apply #'gptel-send args))

(defun macher-agent-gptel-trigger-flush (fsm &rest _args)
  "Broadcast task completion for FSM using the associated agent context."
  (when (and fsm (fboundp 'gptel-fsm-state) (memq (gptel-fsm-state fsm) '(DONE ERRS ABRT)))
    (let ((fsm-state (gptel-fsm-state fsm)))
      (when-let* ((info (ignore-errors (gptel-fsm-info fsm)))
                  (target-buf (plist-get info :buffer)))
        (let* ((raw-ctx (or (plist-get info :macher-agent-context)
                            (macher-agent-resolve-context target-buf)))
               (agent-ctx (when (macher-agent-valid-context-p raw-ctx) raw-ctx)))
          (if (buffer-live-p target-buf)
              (with-current-buffer target-buf
                (when (memq fsm-state '(ERRS ABRT))
                  (setq-local macher-agent-staged-submission nil))
                (when (eq fsm-state 'ABRT)
                  (macher-agent-cancel-scope-abort-buffer target-buf))
                (when (eq macher-agent-active-fsm fsm)
                  (setq-local macher-agent-active-fsm nil)
                  (when (memq fsm-state '(DONE ERRS))
                    (macher-agent-cancel-scope-bind-fsm target-buf nil)))
                (run-hook-with-args 'macher-agent-buffer-flush-hook target-buf fsm-state)
                (when (and agent-ctx
                           (not (eq (macher-agent-unit-state-of target-buf) 'parked)))
                  (macher-agent-run-task-flush-hook agent-ctx)))
            (when agent-ctx
              (macher-agent-run-task-flush-hook agent-ctx))))))))

(defun macher-agent-get-active-fsm (&optional current-fsm)
  "Correlate UI operations using validated CURRENT-FSM."
  (or (and current-fsm
           (not (macher-agent-transit-payload-p current-fsm))
           (not (macher-agent-context-p current-fsm))
           (not (bufferp current-fsm))
           current-fsm)
      (bound-and-true-p macher-agent-active-fsm)
      (bound-and-true-p gptel--fsm)))

(setq macher-agent-active-fsm-function #'macher-agent-get-active-fsm)
(setq macher-agent-fsm-info-function #'gptel-fsm-info)

(defun macher-agent-extract-fsm-info (fsm)
  "Extract info plist from FSM struct."
  (cl-check-type fsm gptel-fsm)
  (gptel-fsm-info fsm))

(defun macher-agent-set-fsm-info (fsm info)
  "Set INFO plist on FSM struct."
  (when fsm
    (setf (gptel-fsm-info fsm) info)
    info))

(defun macher-agent-set-fsm-handlers (fsm handlers)
  "Set HANDLERS alist on FSM struct."
  (when fsm
    (setf (gptel-fsm-handlers fsm) handlers)
    handlers))

(defun macher-agent-notify-tool-status (target-buf label)
  "Display tool execution status LABEL in live TARGET-BUF's `gptel' UI."
  (cl-check-type target-buf buffer)
  (cl-check-type label string)
  (when (buffer-live-p target-buf)
    (with-current-buffer target-buf
      (let ((fsm (or (macher-agent-get-active-fsm)
                     (bound-and-true-p macher-agent-active-fsm)
                     (bound-and-true-p gptel--fsm-last))))
        (if (and fsm (fboundp 'gptel-fsm-info) (fboundp 'gptel--update-tool-call))
            (let* ((info (gptel-fsm-info fsm))
                   (mock-info (copy-sequence info))
                   (spoofed-calls (list (list :name label))))
              (setq mock-info (plist-put mock-info :tool-use spoofed-calls))
              (setq mock-info (plist-put mock-info :buffer target-buf))
              (unwind-protect
                  (progn
                    (macher-agent-set-fsm-info fsm mock-info)
                    (gptel--update-tool-call fsm))
                (macher-agent-set-fsm-info fsm info)))
          (when (fboundp 'gptel--update-status)
            (gptel--update-status
             (concat
              (propertize " Calling tool (" 'face 'mode-line-emphasis)
              (propertize label 'face 'font-lock-keyword-face)
              (propertize ")" 'face 'mode-line-emphasis))))))
      t)))

(defun macher-agent-copy-gptel-session-vars (source-buf &optional target-buf)
  "Copy buffer-local `gptel' session variables from SOURCE-BUF to TARGET-BUF.
TARGET-BUF defaults to `current-buffer'."
  (let ((dst (or target-buf (current-buffer))))
    (when (and (bufferp source-buf) (buffer-live-p source-buf)
               (bufferp dst) (buffer-live-p dst)
               (not (eq source-buf dst)))
      (with-current-buffer dst
        (dolist (var '(gptel-model gptel-backend gptel-temperature
                                   gptel-max-tokens gptel--known-presets gptel-directives))
          (when (boundp var)
            (set (make-local-variable var)
                 (buffer-local-value var source-buf))))))))

(defun macher-agent-bridge-abort (buf)
  "Abort operations exclusively in live BUF object."
  (cl-check-type buf buffer)
  (when (and (buffer-live-p buf) (fboundp 'gptel-abort))
    (with-current-buffer buf
      (condition-case nil
          (gptel-abort buf)
        (wrong-number-of-arguments
         (funcall (symbol-function 'gptel-abort)))))))


;;; Hierarchical Cancellation Scopes & Sync-Then-Async Handoff

(cl-defstruct (macher-agent-cancel-scope
               (:constructor macher-agent-make-cancel-scope))
  "Hierarchical cancellation scope for active turns, PTC runs, and detached work."
  (buffer nil)
  (parent nil)
  (aborted nil :type boolean)
  (cleanups nil)
  (children nil)
  (request-key nil)
  (fsm nil)
  (label nil))

(defun macher-agent-update-parked-header-status (target-buf)
  "Sync TARGET-BUF's header-line status to reflect active detached async work.
Replaces `gptel' `Ready' status on the same tick before redisplay when
TARGET-BUF parks awaiting background sub-agents or detached CLIs."
  (when (and (bufferp target-buf) (buffer-live-p target-buf))
    (with-current-buffer target-buf
      (when (bound-and-true-p gptel-mode)
        (let* ((u (macher-agent-unit-ensure target-buf))
               (labels nil))
          (when (macher-agent-unit-active-batch u)
            (push "delegate_tasks_to_subagents" labels))
          (dolist (scope (macher-agent-unit-detached-clis u))
            (let ((lbl (and (macher-agent-cancel-scope-p scope)
                            (macher-agent-cancel-scope-label scope))))
              (push (if (and (stringp lbl) (not (string-empty-p lbl)))
                        lbl
                      "cli")
                    labels)))
          (when (and (null labels) (macher-agent-unit-pending-push u))
            (dolist (item (macher-agent-unit-pending-push u))
              (let ((lbl (plist-get item :label)))
                (when (and (stringp lbl) (not (string-empty-p lbl)))
                  (push lbl labels)))))
          (setq labels (delete-dups (nreverse labels)))
          (when labels
            (macher-agent-notify-tool-status
             target-buf (string-join labels ", "))))))))

(defvar-local macher-agent-unit-cancel-scope nil
  "Active root `macher-agent-cancel-scope' owned by this buffer.")
(put 'macher-agent-unit-cancel-scope 'permanent-local t)

(defvar macher-agent-active-cancel-scope nil
  "Dynamically bound `macher-agent-cancel-scope' for nested async operations.")

(defun macher-agent-cancel-scope--root (scope)
  "Return the root ancestor of cancel SCOPE."
  (let ((cur scope))
    (while (and (macher-agent-cancel-scope-p cur)
                (macher-agent-cancel-scope-parent cur))
      (setq cur (macher-agent-cancel-scope-parent cur)))
    cur))

(defun macher-agent-cancel-scope--has-resources-p (scope)
  "Return non-nil when SCOPE or any descendant holds active cleanup thunks."
  (and (macher-agent-cancel-scope-p scope)
       (not (macher-agent-cancel-scope-aborted scope))
       (or (not (null (macher-agent-cancel-scope-cleanups scope)))
           (cl-some #'macher-agent-cancel-scope--has-resources-p
                    (macher-agent-cancel-scope-children scope)))))

(defun macher-agent-cancel-scope--sync-request-alist (root-scope)
  "Synchronise ROOT-SCOPE registration in `gptel--request-alist'."
  (when (and (macher-agent-cancel-scope-p root-scope)
             (null (macher-agent-cancel-scope-parent root-scope))
             (boundp 'gptel--request-alist))
    (let* ((buf (macher-agent-cancel-scope-buffer root-scope))
           (req-key (macher-agent-cancel-scope-request-key root-scope))
           (has-res (and (bufferp buf)
                         (buffer-live-p buf)
                         (macher-agent-cancel-scope--has-resources-p root-scope))))
      (if has-res
          (let* ((key (or req-key (list 'macher-agent-cancel-scope buf)))
                 (live-fsm (or (let ((f (macher-agent-cancel-scope-fsm root-scope)))
                                 (when (and f (recordp f)) f))
                               (buffer-local-value 'macher-agent-active-fsm buf)
                               (gptel-make-fsm :state 'TOOL
                                               :info (list :buffer buf)
                                               :handlers (list (cons 'ABRT (list #'ignore))))))
                 (abort-fn (lambda ()
                             (macher-agent-cancel-scope-abort root-scope))))
            (setf (macher-agent-cancel-scope-request-key root-scope) key)
            (setf (alist-get key gptel--request-alist)
                  (cons live-fsm abort-fn)))
        (when req-key
          (setf (alist-get req-key gptel--request-alist nil 'remove) nil)
          (setf (macher-agent-cancel-scope-request-key root-scope) nil))))))

(defun macher-agent-cancel-scope-ensure (&optional buf fsm)
  "Return or create the live root `macher-agent-cancel-scope' on BUF.
When FSM is non-nil, associate FSM with the root scope."
  (let ((target-buf (or (and (bufferp buf) (buffer-live-p buf) buf)
                        (current-buffer))))
    (with-current-buffer target-buf
      (let ((cur macher-agent-unit-cancel-scope))
        (if (and (macher-agent-cancel-scope-p cur)
                 (not (macher-agent-cancel-scope-aborted cur)))
            (progn
              (when fsm
                (setf (macher-agent-cancel-scope-fsm cur) fsm)
                (macher-agent-cancel-scope--sync-request-alist cur))
              cur)
          (let ((fresh (macher-agent-make-cancel-scope
                        :buffer target-buf
                        :fsm (or fsm (bound-and-true-p macher-agent-active-fsm)))))
            (setq-local macher-agent-unit-cancel-scope fresh)
            fresh))))))

(defun macher-agent-cancel-scope-current (&optional buf)
  "Return dynamically active cancel scope or BUF's root unit cancel scope."
  (if (macher-agent-cancel-scope-p macher-agent-active-cancel-scope)
      macher-agent-active-cancel-scope
    (macher-agent-cancel-scope-ensure buf)))

(defun macher-agent-cancel-scope-aborted-p (scope)
  "Return non-nil when cancel SCOPE has been aborted."
  (and (macher-agent-cancel-scope-p scope)
       (macher-agent-cancel-scope-aborted scope)))

(defun macher-agent-cancel-scope-active-p (&optional buf)
  "Return non-nil when BUF's root cancel scope holds live resources."
  (let ((target-buf (or (and (bufferp buf) (buffer-live-p buf) buf)
                        (current-buffer))))
    (when (buffer-live-p target-buf)
      (macher-agent-cancel-scope--has-resources-p
       (buffer-local-value 'macher-agent-unit-cancel-scope target-buf)))))

(defun macher-agent-cancel-scope-make-child (parent)
  "Create a child `macher-agent-cancel-scope' linked to PARENT."
  (cl-check-type parent macher-agent-cancel-scope)
  (let* ((aborted-p (macher-agent-cancel-scope-aborted parent))
         (child (macher-agent-make-cancel-scope
                 :buffer (macher-agent-cancel-scope-buffer parent)
                 :parent (unless aborted-p parent)
                 :aborted aborted-p)))
    (unless aborted-p
      (push child (macher-agent-cancel-scope-children parent)))
    child))

(defun macher-agent-cancel-scope-register (scope cleanup-fn)
  "Register zero-arg CLEANUP-FN on SCOPE.
If SCOPE is already aborted, invoke CLEANUP-FN immediately and return nil."
  (when (and (macher-agent-cancel-scope-p scope) (functionp cleanup-fn))
    (if (macher-agent-cancel-scope-aborted scope)
        (progn
          (ignore-errors (funcall cleanup-fn))
          nil)
      (push cleanup-fn (macher-agent-cancel-scope-cleanups scope))
      (macher-agent-cancel-scope--sync-request-alist
       (macher-agent-cancel-scope--root scope))
      cleanup-fn)))

(defun macher-agent-cancel-scope-unregister (scope cleanup-fn)
  "Unregister CLEANUP-FN from SCOPE and update `gptel--request-alist'."
  (when (and (macher-agent-cancel-scope-p scope) cleanup-fn)
    (setf (macher-agent-cancel-scope-cleanups scope)
          (delq cleanup-fn (macher-agent-cancel-scope-cleanups scope)))
    (macher-agent-cancel-scope--sync-request-alist
     (macher-agent-cancel-scope--root scope))))

(defun macher-agent-cancel-scope-detach (scope)
  "Detach a completed non-aborted child SCOPE from its parent cleanly."
  (when (macher-agent-cancel-scope-p scope)
    (when-let* ((parent (macher-agent-cancel-scope-parent scope)))
      (setf (macher-agent-cancel-scope-children parent)
            (delq scope (macher-agent-cancel-scope-children parent)))
      (setf (macher-agent-cancel-scope-parent scope) nil)
      (macher-agent-cancel-scope--sync-request-alist
       (macher-agent-cancel-scope--root parent)))))

(defun macher-agent-cancel-scope-reparent (scope new-parent)
  "Atomically move child SCOPE to NEW-PARENT (used on async handoff).
If NEW-PARENT is already aborted, abort SCOPE immediately."
  (when (and (macher-agent-cancel-scope-p scope)
             (macher-agent-cancel-scope-p new-parent)
             (not (eq scope new-parent)))
    (let ((old-parent (macher-agent-cancel-scope-parent scope)))
      (when old-parent
        (setf (macher-agent-cancel-scope-children old-parent)
              (delq scope (macher-agent-cancel-scope-children old-parent))))
      (if (macher-agent-cancel-scope-aborted new-parent)
          (progn
            (setf (macher-agent-cancel-scope-parent scope) nil)
            (macher-agent-cancel-scope-abort scope))
        (setf (macher-agent-cancel-scope-parent scope) new-parent
              (macher-agent-cancel-scope-buffer scope)
              (macher-agent-cancel-scope-buffer new-parent))
        (unless (memq scope (macher-agent-cancel-scope-children new-parent))
          (push scope (macher-agent-cancel-scope-children new-parent)))
        (macher-agent-cancel-scope--sync-request-alist
         (macher-agent-cancel-scope--root new-parent)))
      (when old-parent
        (macher-agent-cancel-scope--sync-request-alist
         (macher-agent-cancel-scope--root old-parent))))))

(defun macher-agent-cancel-scope-bind-fsm (buf fsm)
  "Associate FSM (or nil when parked) with BUF's root cancel scope."
  (when (and (bufferp buf) (buffer-live-p buf))
    (when-let* ((scope (buffer-local-value 'macher-agent-unit-cancel-scope buf)))
      (when (and (macher-agent-cancel-scope-p scope)
                 (not (macher-agent-cancel-scope-aborted scope)))
        (setf (macher-agent-cancel-scope-fsm scope) fsm)
        (macher-agent-cancel-scope--sync-request-alist scope)))))

(defun macher-agent-cancel-scope-abort (scope)
  "Idempotently abort SCOPE, all descendant scopes, and all cleanup thunks."
  (when (and (macher-agent-cancel-scope-p scope)
             (not (macher-agent-cancel-scope-aborted scope)))
    (setf (macher-agent-cancel-scope-aborted scope) t)
    (let ((parent (macher-agent-cancel-scope-parent scope))
          (buf (macher-agent-cancel-scope-buffer scope))
          (req-key (macher-agent-cancel-scope-request-key scope))
          (children (copy-sequence (macher-agent-cancel-scope-children scope)))
          (cleanups (copy-sequence (macher-agent-cancel-scope-cleanups scope))))
      (setf (macher-agent-cancel-scope-parent scope) nil
            (macher-agent-cancel-scope-request-key scope) nil
            (macher-agent-cancel-scope-children scope) nil
            (macher-agent-cancel-scope-cleanups scope) nil)
      (when (and req-key (boundp 'gptel--request-alist))
        (setf (alist-get req-key gptel--request-alist nil 'remove) nil))
      (when (and (null parent) (bufferp buf) (buffer-live-p buf)
                 (eq (buffer-local-value 'macher-agent-unit-cancel-scope buf) scope))
        (with-current-buffer buf
          (setq-local macher-agent-unit-cancel-scope nil)))
      (when parent
        (setf (macher-agent-cancel-scope-children parent)
              (delq scope (macher-agent-cancel-scope-children parent)))
        (macher-agent-cancel-scope--sync-request-alist
         (macher-agent-cancel-scope--root parent)))
      (dolist (child children)
        (macher-agent-cancel-scope-abort child))
      (dolist (fn cleanups)
        (ignore-errors (funcall fn))))))

(defun macher-agent-cancel-scope-abort-buffer (&optional buf)
  "Abort any active root cancel scope on BUF."
  (let ((target-buf (or (and (bufferp buf) (buffer-live-p buf) buf)
                        (current-buffer))))
    (when (buffer-live-p target-buf)
      (when-let* ((scope (buffer-local-value 'macher-agent-unit-cancel-scope target-buf)))
        (macher-agent-cancel-scope-abort scope)))))

(defun macher-agent--on-kill-buffer-cancel-scope ()
  "Abort any live cancel scope owned by the buffer being killed."
  (when macher-agent-unit-cancel-scope
    (macher-agent-cancel-scope-abort macher-agent-unit-cancel-scope)))

(defcustom macher-agent-async-handoff-timeout 10.0
  "Seconds before an async tool hands off to background completion push.
Calls finishing within this threshold return their full result inline.
Calls still running after this threshold resolve immediately with an
async handoff notice and push their final result via a deferred wire-only
continuation turn on completion.  Set to nil or 0 to disable handoff."
  :type '(choice (const :tag "Disable handoff" nil) number)
  :group 'macher-agent)

(cl-defun macher-agent-async-handoff
    (&key buffer label timeout callback start-fn on-handoff on-push
          (kind :cli) (handoff :auto))
  "Execute async work START-FN with a sync-then-async handoff window.
BUFFER is the owning agent buffer, LABEL describes the operation, and
CALLBACK receives either the inline result or the handoff notice when
TIMEOUT elapses.  START-FN is invoked with `(FINISH-FN)' inside a child
`macher-agent-cancel-scope'.  On handoff, the work scope is reparented
to BUFFER's root scope so PTC completion does not abort it while
`gptel-abort' or `kill-buffer' does, and ON-HANDOFF is called with
`(WORK-SCOPE)'.  When detached work completes, ON-PUSH (or
`macher-agent-enqueue-push-function') is invoked with
`(BUFFER LABEL RESULT KIND)'.  HANDOFF controls whether handoff is
enabled (`:auto', t, or nil)."
  (cl-check-type callback function)
  (cl-check-type start-fn function)
  (let* ((target-buf (or (and (bufferp buffer) (buffer-live-p buffer) buffer)
                         (current-buffer)))
         (unit (and (buffer-live-p target-buf) (macher-agent-unit-ensure target-buf)))
         (captured-inline-skills
          (when (buffer-live-p target-buf)
            (let* ((af (or (buffer-local-value 'macher-agent-active-fsm target-buf)
                           (macher-agent-get-active-fsm)))
                   (af-info (and af (fboundp 'gptel-fsm-info)
                                 (ignore-errors (gptel-fsm-info af)))))
              (copy-sequence (and (macher-agent-plist-p af-info)
                                  (plist-get af-info :inline-skills))))))
         (unit-scope (macher-agent-cancel-scope-ensure target-buf))
         (parent-scope (if (macher-agent-cancel-scope-p macher-agent-active-cancel-scope)
                           macher-agent-active-cancel-scope
                         unit-scope))
         (work-scope (macher-agent-cancel-scope-make-child parent-scope))
         (_ (setf (macher-agent-cancel-scope-label work-scope) label))
         (eff-timeout (if (numberp timeout) timeout macher-agent-async-handoff-timeout))
         (push-fn (or on-push macher-agent-enqueue-push-function))
         (enable-handoff
          (and handoff
               (numberp eff-timeout)
               (> eff-timeout 0)
               (functionp push-fn)
               (or (eq handoff t)
                   (and (buffer-live-p target-buf)
                        (or (buffer-local-value 'macher-agent-active-fsm target-buf)
                            (macher-agent-cancel-scope-p macher-agent-active-cancel-scope))))))
         (settled nil)
         (handed-off nil)
         (handoff-timer nil)
         (abort-cleanup nil))
    (when (and unit (eq kind :cli) (eq (macher-agent-unit-state unit) 'running))
      (macher-agent-unit-set-state target-buf 'sync-cli))
    (setq abort-cleanup
          (lambda ()
            (setq settled t)
            (when (timerp handoff-timer)
              (cancel-timer handoff-timer)
              (setq handoff-timer nil))
            (when (and unit (eq kind :cli))
              (setf (macher-agent-unit-detached-clis unit)
                    (delq work-scope (macher-agent-unit-detached-clis unit)))
              (when (and (buffer-live-p target-buf)
                         (eq (macher-agent-unit-state unit) 'sync-cli))
                (macher-agent-unit-set-state target-buf 'running)))))
    (macher-agent-cancel-scope-register work-scope abort-cleanup)
    (let ((finish-fn
           (lambda (result)
             (unless (or settled (macher-agent-cancel-scope-aborted-p work-scope))
               (setq settled t)
               (when (timerp handoff-timer)
                 (cancel-timer handoff-timer)
                 (setq handoff-timer nil))
               (when (and unit (eq kind :cli))
                 (setf (macher-agent-unit-detached-clis unit)
                       (delq work-scope (macher-agent-unit-detached-clis unit)))
                 (when (and (not handed-off)
                            (buffer-live-p target-buf)
                            (eq (macher-agent-unit-state unit) 'sync-cli))
                   (macher-agent-unit-set-state target-buf 'running))
                 (when (and handed-off
                            (buffer-live-p target-buf)
                            (eq (macher-agent-unit-state unit) 'parked))
                   (macher-agent-update-parked-header-status target-buf)))
               (macher-agent-cancel-scope-unregister work-scope abort-cleanup)
               (macher-agent-cancel-scope-detach work-scope)
               (if handed-off
                   (when (and (buffer-live-p target-buf) (functionp push-fn))
                     (condition-case nil
                         (funcall push-fn target-buf label result kind captured-inline-skills)
                       (wrong-number-of-arguments
                        (funcall push-fn target-buf label result kind))))
                 (if (buffer-live-p target-buf)
                     (with-current-buffer target-buf
                       (funcall callback result))
                   (funcall callback result)))))))
      (when enable-handoff
        (setq handoff-timer
              (run-at-time
               eff-timeout nil
               (lambda ()
                 (setq handoff-timer nil)
                 (unless (or settled handed-off
                             (macher-agent-cancel-scope-aborted-p work-scope))
                   (setq handed-off t)
                   (macher-agent-cancel-scope-reparent work-scope unit-scope)
                   (when (and unit (eq kind :cli))
                     (cl-pushnew work-scope (macher-agent-unit-detached-clis unit) :test #'eq)
                     (when (and (buffer-live-p target-buf)
                                (eq (macher-agent-unit-state unit) 'sync-cli))
                       (macher-agent-unit-set-state target-buf 'running)))
                   (when (functionp on-handoff)
                     (funcall on-handoff work-scope))
                   (let ((notice
                          (format
                           "[ASYNC HANDOFF] %s is still running in the background (exceeded %.1fs sync window).\nIts edits and results are NOT ready or merged yet. Do NOT poll, re-run it, run tests/checks on its work, inspect its target files, or make empty tool calls.\nSTOP calling tools now unless you have completely unrelated independent work — reply briefly in plain text and end your turn; the full output will be pushed to you automatically as soon as it finishes."
                           (or label "Background operation")
                           (float eff-timeout))))
                     (if (buffer-live-p target-buf)
                         (with-current-buffer target-buf
                           (funcall callback notice))
                       (funcall callback notice))))))))
      (let ((macher-agent-active-cancel-scope work-scope))
        (condition-case err
            (funcall start-fn finish-fn)
          (error
           (funcall finish-fn (format "ERROR: %s" (error-message-string err))))))
      work-scope)))

(provide 'macher-agent-gptel)
;;; macher-agent-gptel.el ends here
