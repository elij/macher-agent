;;; macher-agent-sandbox.el --- Sandboxed PTC evaluator for Macher Agent -*- lexical-binding: t; -*-

;; Author: Elijah Charles
;; Version: 0.8.3.76
;; Package-Requires: ((emacs "30.1") (gptel "0.9.9.6") (macher-agent "0.8.3.74"))
;; Keywords: convenience, gptel, llm
;; URL: https://github.com/elij/macher-agent
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;;
;; Sandboxed Programmatic Tool Calling (PTC) evaluator plugin for
;; Macher Agent.  Provides a generator-based Emacs Lisp interpreter
;; that suspends on declared tool primitives, isolates workspace-local
;; `ptc-function' overrides, injects PTC prompt instructions and the
;; `ptc_execution' tool via the `macher-agent' pipeline, and manages
;; buffer-local PTC primitive state across skill transitions.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'ansi-color)
(require 'seq)
(require 'generator)
(require 'byte-opt)
(require 'gptel)
(require 'macher-agent)

(declare-function org-cycle "org" (&optional arg))

(defvar gptel-tools)
(defvar gptel-model)
(defvar gptel-pre-tool-call-functions)
(defvar gptel-post-tool-call-functions)
(defvar gptel-include-tool-results)
(defvar gptel-prompt-transform-functions)
(defvar macher-agent-ptc-execution-tool)
(defvar macher-agent-active-fsm)
(defvar macher-agent-extra-authorised-tools)
(defvar macher-agent-prepare-wire-prompt-hook)

(defconst macher-agent-sandbox--package-dir
  (file-name-directory (or load-file-name buffer-file-name default-directory))
  "Directory containing the `macher-agent-sandbox' library.")

(defun macher-agent-sandbox-skills-directory ()
  "Return the bundled skills directory for `macher-agent-sandbox', or nil."
  (let ((dir (expand-file-name "skills" macher-agent-sandbox--package-dir)))
    (when (file-directory-p dir)
      dir)))

;;;; Owned PTC State & Workspace Override Isolation

(funcall #'defvaralias 'macher-ptc-only 'macher-agent-sandbox-ptc-only
         "Global toggle for PTC-only mode across buffers.")

(defcustom macher-agent-sandbox-ptc-only nil
  "When non-nil, operate in PTC-only mode across buffers.
All enabled tools for a transmission (including auto-injected tools) are
stripped from the declared tool list so only `ptc_execution' is exposed,
while the stripped tools become callable Emacs Lisp functions inside the
PTC sandbox."
  :type 'boolean
  :group 'macher-agent)

(defun macher-agent-sandbox-ptc-only-p ()
  "Return non-nil when global PTC-only mode is enabled."
  (and macher-agent-sandbox-ptc-only t))

(defcustom macher-agent-sandbox-async-yield t
  "When non-nil, yield cooperatively to the Emacs event loop during PTC runs.
In interactive Emacs sessions, `macher-agent-sandbox-execute-ptc-script'
defers script startup and yields between time slices via timers so long
scripts and loops do not freeze the editor."
  :type 'boolean
  :group 'macher-agent)

(defcustom macher-agent-sandbox-time-slice-seconds 0.015
  "Maximum continuous CPU slice in seconds before yielding during PTC runs."
  :type 'number
  :group 'macher-agent)

(defcustom macher-agent-sandbox-max-cpu-seconds 30.0
  "Maximum cumulative interpreter CPU time in seconds for a single PTC script.
Time spent waiting on asynchronous tools does not count against this
budget.  Set to nil or 0 to disable the limit."
  :type '(choice (const :tag "Unlimited" nil) number)
  :group 'macher-agent)

(defvar macher-agent-sandbox--force-async-yield nil
  "When non-nil, force timer-based cooperative yielding even in batch mode.")

(defvar macher-agent-sandbox--pure-primitives-cache nil
  "Cached base hash table of pure host and temp-buffer sandbox operations.")

(defvar macher-agent-sandbox--active-ptc-prim-cache nil
  "Cached `(LIST . HASH-TABLE)' mapping active PTC primitive symbols to t.")

(defvar macher-agent-sandbox--gptel-tools-prim-cache nil
  "Cached `(TOOLS . HASH-TABLE)' mapping fallback `gptel-tools' symbols to t.")

(defvar macher-agent-sandbox--slice-deadline nil
  "Timestamp deadline for the current cooperative PTC time slice.")

(defvar macher-agent-sandbox--slice-start-time nil
  "Timestamp when the current PTC interpreter slice began.")

(defvar macher-agent-sandbox--cpu-budget-remaining nil
  "Remaining interpreter CPU budget in seconds for the current PTC slice.")

(defconst macher-agent-sandbox--yield-marker (make-symbol "ptc-yield-slice")
  "Sentinel yielded by the sandbox evaluator to request an event-loop turn.")

(defun macher-agent-sandbox--should-yield-p ()
  "Return non-nil when PTC execution should yield via Emacs timers."
  (or macher-agent-sandbox--force-async-yield
      (and macher-agent-sandbox-async-yield (not noninteractive))))

(put 'macher-agent-sandbox-fatal 'error-conditions '(macher-agent-sandbox-fatal))
(put 'macher-agent-sandbox-fatal 'error-message "Fatal PTC sandbox termination")

(put 'macher-agent-sandbox-budget-exceeded 'error-conditions
     '(macher-agent-sandbox-budget-exceeded macher-agent-sandbox-fatal))
(put 'macher-agent-sandbox-budget-exceeded 'error-message
     "PTC script exceeded maximum CPU execution time")

(defun macher-agent-sandbox--check-budget-and-yield-p ()
  "Enforce the PTC CPU budget and return non-nil if the slice should yield."
  (let ((now (float-time)))
    (when (and macher-agent-sandbox--cpu-budget-remaining
               macher-agent-sandbox--slice-start-time
               (> (- now macher-agent-sandbox--slice-start-time)
                  macher-agent-sandbox--cpu-budget-remaining))
      (signal 'macher-agent-sandbox-budget-exceeded
              (list (format "PTC script exceeded maximum CPU execution time (%.1fs)"
                            (or macher-agent-sandbox-max-cpu-seconds 30.0)))))
    (and macher-agent-sandbox--slice-deadline
         (>= now macher-agent-sandbox--slice-deadline))))

(defvar-local macher-agent-sandbox-active-ptc-primitives nil
  "List of active Programmatic Tool Calling primitive symbols or names.")
(put 'macher-agent-sandbox-active-ptc-primitives 'permanent-local t)

(defvar-local macher-agent-sandbox-active-ptc-tools nil
  "List of active `gptel-tool' structs allowed inside PTC execution.")
(put 'macher-agent-sandbox-active-ptc-tools 'permanent-local t)

(defvar macher-agent-sandbox-active-ptc-execution nil
  "Dynamic flag bound non-nil while executing inside a PTC script.")

(defvar-local macher-agent-sandbox-bypass nil
  "When non-nil in a buffer, run PTC scripts with full host Emacs Lisp.
PTC tool primitives remain callable and suspend asynchronously as usual,
while non-PTC expressions evaluate natively with `eval' in the live
Emacs session.")
(put 'macher-agent-sandbox-bypass 'permanent-local t)

(defvar macher-agent-sandbox--bypass-active nil
  "Dynamic flag bound non-nil while executing a bypassed PTC script.")

(defvar macher-agent-sandbox--exec-state nil
  "Dynamic reference to the active PTC execution state plist.")

(defvar-local macher-agent-sandbox--cached-baseline-ptc-primitives nil
  "Cached `macher-agent-sandbox-active-ptc-primitives' before `use_skill'.")
(put 'macher-agent-sandbox--cached-baseline-ptc-primitives 'permanent-local t)

(defvar-local macher-agent-sandbox--cached-baseline-ptc-tools nil
  "Cached `macher-agent-sandbox-active-ptc-tools' before `use_skill'.")
(put 'macher-agent-sandbox--cached-baseline-ptc-tools 'permanent-local t)

(defvar-local macher-agent-sandbox--cached-baseline-set nil
  "Non-nil when `macher-agent-sandbox--cached-baseline-ptc-primitives' is set.")
(put 'macher-agent-sandbox--cached-baseline-set 'permanent-local t)

(defvar macher-agent-sandbox-workspace-tool-overrides
  (make-hash-table :test 'eq :weakness 'key)
  "Weak table mapping workspace tools to isolated `ptc-function' closures.")

(defconst macher-agent-sandbox--host-callback-tag
  (make-symbol "sandbox-host-callback")
  "Uninterned tag wrapping host callbacks passed into sandbox closures.")

(defconst macher-agent-sandbox--workspace-tool-safe-macros
  '(lambda prog2 when unless dolist dotimes push pop
           when-let when-let* if-let if-let* and-let*
           ignore-errors pcase pcase-let pcase-let* rx
           cl-labels cl-flet cl-loop cl-case cl-ecase
           cl-block cl-return cl-return-from cl-destructuring-bind
           cl-pushnew cl-incf cl-decf
           with-temp-buffer save-excursion save-match-data
           macher-agent-with-presentation-context
           \` \, \,@)
  "Standard side-effect-free macros permitted in workspace tool scripts.")

(defconst macher-agent-sandbox--workspace-tool-forbidden-forms
  '(eval-when-compile eval-and-compile cl-eval-when
                      defmacro cl-defmacro defun cl-defun defvar defcustom defconst
                      defalias fset eval advice-add setq-default load autoload)
  "Definition and load-time forms rejected before workspace macroexpansion.")

(defconst macher-agent-sandbox--workspace-tool-allowed-requires
  '(cl-lib subr-x seq gptel macher-agent-core macher-agent-tools
           macher-agent-sandbox)
  "Feature symbols accepted as no-ops by `require' in workspace tool scripts.")

(defconst macher-agent-sandbox--workspace-tool-extra-pure-ops
  '(error signal delete-dups delq delete nreverse sort nconc
          plist-put plist-member aset puthash remhash gethash make-hash-table
          copy-sequence copy-alist alist-get assoc assq rassoc rassq
          member memq append cl-delete-duplicates cl-find cl-position
          cl-count cl-count-if cl-subsetp cl-set-difference cl-intersection
          cl-union secure-hash string-join string-prefix-p string-suffix-p
          string-blank-p string-empty-p string< file-name-absolute-p
          file-relative-name macher-agent-valid-context-p)
  "Additional pure helpers exposed to sandboxed workspace tool scripts.")

(defun macher-agent-sandbox--check-workspace-tool-forms (forms)
  "Verify FORMS contain no forbidden definitions or unapproved macros."
  (cl-labels
      ((walk-list (items)
         (let ((cur items))
           (while (consp cur)
             (walk (car cur))
             (setq cur (cdr cur)))))
       (walk-bq (node)
         (cond
          ((consp node)
           (if (memq (car node) '(\, \,@))
               (walk-list (cdr node))
             (walk-bq (car node))
             (walk-bq (cdr node))))
          ((vectorp node)
           (dotimes (i (length node))
             (walk-bq (aref node i))))))
       (walk-bindings (bindings)
         (let ((cur bindings))
           (while (consp cur)
             (let ((b (car cur)))
               (when (consp b)
                 (walk-list (cdr b))))
             (setq cur (cdr cur)))))
       (walk (form)
         (when (consp form)
           (let ((op (car form)))
             (cond
              ((eq op 'quote) nil)
              ((eq op '\`)
               (walk-bq (cadr form)))
              ((memq op '(lambda macher-agent-with-presentation-context))
               (walk-list (cddr form)))
              ((memq op '(let let* when-let when-let* if-let if-let* and-let*))
               (when (listp (cadr form))
                 (walk-bindings (cadr form)))
               (walk-list (cddr form)))
              ((memq op '(cl-labels cl-flet))
               (when (listp (cadr form))
                 (dolist (fn-def (cadr form))
                   (when (consp fn-def)
                     (walk-list (cddr fn-def)))))
               (walk-list (cddr form)))
              ((eq op 'condition-case)
               (walk (nth 2 form))
               (dolist (handler (nthcdr 3 form))
                 (when (consp handler)
                   (walk-list (cdr handler)))))
              ((memq op '(cl-case cl-ecase))
               (walk (cadr form))
               (dolist (clause (cddr form))
                 (when (consp clause)
                   (walk-list (cdr clause)))))
              ((symbolp op)
               (when (memq op macher-agent-sandbox--workspace-tool-forbidden-forms)
                 (error "Forbidden form in workspace tool script: %s" op))
               (when (and (fboundp op)
                          (macrop op)
                          (not (memq op macher-agent-sandbox--workspace-tool-safe-macros)))
                 (error "Forbidden macro in workspace tool script: %s" op))
               (walk-list (cdr form)))
              (t
               (walk-list form)))))))
    (dolist (f forms)
      (walk f))))

(defun macher-agent-sandbox--tag-host-fn (fn)
  "Wrap host function FN with `macher-agent-sandbox--host-callback-tag'."
  (if (and (consp fn) (eq (car fn) macher-agent-sandbox--host-callback-tag))
      fn
    (cons macher-agent-sandbox--host-callback-tag fn)))

(defun macher-agent-sandbox--unwrap-host-fn (val)
  "Unwrap VAL when tagged with `macher-agent-sandbox--host-callback-tag'."
  (if (and (consp val)
           (eq (car val) macher-agent-sandbox--host-callback-tag)
           (functionp (cdr val)))
      (cdr val)
    val))

(defvar macher-agent-sandbox--globals nil
  "Dynamic global variable environment for the active guest execution.")

(defvar macher-agent-sandbox--primitives nil
  "Dynamic allowed host primitive operations for the active guest execution.")

(defvar macher-agent-sandbox--functions nil
  "Dynamic guest function definitions for the active guest execution.")

(defconst macher-agent-sandbox--unbound (make-symbol "unbound")
  "Mark unbound variables in the sandbox environment.")

(defvar macher-agent-sandbox--temp-buffer-state nil
  "Per-execution plist tracking sandbox-owned temporary scratch buffers.")

(defvar macher-agent-sandbox--macroexpand-env)
(defvar macher-agent-sandbox--workspace-macroexpand-env)

(defun macher-agent-sandbox--eval-forms-sync (forms primitives globals functions &optional cpu-budget)
  "Evaluate expanded FORMS synchronously in the PTC sandbox interpreter.
Uses PRIMITIVES, GLOBALS, FUNCTIONS, and optional CPU-BUDGET seconds."
  (let* ((macher-agent-sandbox--primitives primitives)
         (macher-agent-sandbox--globals globals)
         (macher-agent-sandbox--functions functions)
         (macher-agent-sandbox--bypass-active nil)
         (macher-agent-sandbox--force-async-yield nil)
         (macher-agent-sandbox-async-yield nil)
         (macher-agent-sandbox--temp-buffer-state (list :stack nil :all nil))
         (macher-agent-sandbox--exec-state
          (list :functions functions :has-sandbox-closures t))
         (macher-agent-sandbox--slice-start-time (float-time))
         (macher-agent-sandbox--slice-deadline nil)
         (macher-agent-sandbox--cpu-budget-remaining (or cpu-budget 5.0))
         (macher-agent-sandbox-active-ptc-primitives nil)
         (macher-agent-sandbox-active-ptc-tools nil)
         (result nil))
    (unwind-protect
        (dolist (form forms result)
          (let ((iter (macher-agent-sandbox--eval-iter form nil)))
            (setq result
                  (condition-case iter-err
                      (while t
                        (let ((step (iter-next iter nil)))
                          (when (macher-agent-tool-call-p step)
                            (error "Unexpected PTC tool call in workspace script: %S"
                                   (macher-agent-tool-call-name step)))))
                    (iter-end-of-sequence (cdr iter-err))))))
      (macher-agent-sandbox--cleanup-temp-buffers macher-agent-sandbox--temp-buffer-state))))

(defun macher-agent-sandbox--call-sandbox-closure (closure args primitives globals functions &optional cpu-budget)
  "Invoke sandbox CLOSURE with host ARGS inside the PTC interpreter.
Uses PRIMITIVES, GLOBALS, FUNCTIONS, and optional CPU-BUDGET seconds."
  (let* ((macher-agent-sandbox--primitives primitives)
         (macher-agent-sandbox--globals globals)
         (macher-agent-sandbox--functions functions)
         (macher-agent-sandbox--bypass-active nil)
         (macher-agent-sandbox--force-async-yield nil)
         (macher-agent-sandbox-async-yield nil)
         (macher-agent-sandbox--temp-buffer-state (list :stack nil :all nil))
         (macher-agent-sandbox--exec-state
          (list :functions functions :has-sandbox-closures t))
         (macher-agent-sandbox--slice-start-time (float-time))
         (macher-agent-sandbox--slice-deadline nil)
         (macher-agent-sandbox--cpu-budget-remaining (or cpu-budget 10.0))
         (macher-agent-sandbox-active-ptc-primitives nil)
         (macher-agent-sandbox-active-ptc-tools nil)
         (tagged-args
          (mapcar (lambda (a)
                    (if (functionp a)
                        (macher-agent-sandbox--tag-host-fn a)
                      a))
                  args))
         (iter (macher-agent-sandbox--apply-closure-iter closure tagged-args))
         (res nil))
    (unwind-protect
        (setq res
              (condition-case iter-err
                  (while t
                    (let ((step (iter-next iter nil)))
                      (when (macher-agent-tool-call-p step)
                        (error "Unexpected PTC tool call in workspace closure: %S"
                               (macher-agent-tool-call-name step)))))
                (iter-end-of-sequence (cdr iter-err))))
      (macher-agent-sandbox--cleanup-temp-buffers macher-agent-sandbox--temp-buffer-state))
    (macher-agent-sandbox--bridge-sandbox-value res primitives globals functions)))

(defun macher-agent-sandbox--bridge-sandbox-value (val primitives globals functions)
  "Convert sandbox closure VAL into a host callable, or unwrap host tags.
Bridged closures execute under PRIMITIVES, GLOBALS, and FUNCTIONS."
  (cond
   ((and (consp val)
         (eq (car val) macher-agent-sandbox--host-callback-tag)
         (functionp (cdr val)))
    (cdr val))
   ((and (consp val) (eq (car val) 'closure))
    (lambda (&rest args)
      (macher-agent-sandbox--call-sandbox-closure
       val args primitives globals functions)))
   ((and (consp val) (eq (car val) 'lambda))
    (let ((closure (list 'closure (cadr val) (cddr val) nil)))
      (lambda (&rest args)
        (macher-agent-sandbox--call-sandbox-closure
         closure args primitives globals functions))))
   (t val)))

(defun macher-agent-sandbox--jailed-resolve-path (path jail-root)
  "Resolve PATH strictly inside JAIL-ROOT, or signal an error on escape."
  (let* ((canon-jail (file-name-as-directory (file-truename (expand-file-name jail-root))))
         (expanded (expand-file-name path canon-jail))
         (canon (if (file-exists-p expanded)
                    (file-truename expanded)
                  (let* ((dir (file-name-directory expanded))
                         (base (file-name-nondirectory expanded)))
                    (if (and dir (file-exists-p dir))
                        (expand-file-name base (file-name-as-directory (file-truename dir)))
                      expanded)))))
    (unless (or (string= (file-name-as-directory canon) canon-jail)
                (string-prefix-p canon-jail canon))
      (error "Path '%s' escapes sandbox directory" path))
    canon))

(defun macher-agent-sandbox--bridge-resolve-dir-fn (val primitives globals functions)
  "Bridge `:resolve-dir-fn' sandbox closure VAL with jailed FS inspection.
Copies PRIMITIVES and exposes read-only `file-exists-p',
`file-directory-p', `directory-files', and
`directory-files-recursively' strictly confined to the sandbox base
directory, using GLOBALS and FUNCTIONS."
  (if (not (and (consp val) (memq (car val) '(closure lambda))))
      (macher-agent-sandbox--unwrap-host-fn val)
    (let ((closure (if (eq (car val) 'lambda)
                       (list 'closure (cadr val) (cddr val) nil)
                     val)))
      (lambda (base-dir rel-cwd sub)
        (let ((jailed-prims (copy-hash-table primitives)))
          (puthash 'file-exists-p
                   (lambda (p)
                     (file-exists-p
                      (macher-agent-sandbox--jailed-resolve-path p base-dir)))
                   jailed-prims)
          (puthash 'file-directory-p
                   (lambda (p)
                     (file-directory-p
                      (macher-agent-sandbox--jailed-resolve-path p base-dir)))
                   jailed-prims)
          (puthash 'directory-files
                   (lambda (dir &optional full match nosort count)
                     (directory-files
                      (macher-agent-sandbox--jailed-resolve-path dir base-dir)
                      full match nosort count))
                   jailed-prims)
          (puthash 'directory-files-recursively
                   (lambda (dir regexp &optional include-directories)
                     (directory-files-recursively
                      (macher-agent-sandbox--jailed-resolve-path dir base-dir)
                      regexp include-directories))
                   jailed-prims)
          (macher-agent-sandbox--call-sandbox-closure
           closure (list base-dir rel-cwd sub) jailed-prims globals functions))))))

(defun macher-agent-sandbox--build-workspace-loader-primitives (globals functions ptc-table)
  "Construct the PTC primitive table for sandboxed workspace tool scripts.
Uses GLOBALS, FUNCTIONS, and isolated PTC-TABLE for scoped `put'/`get'."
  (let ((prims (copy-hash-table (macher-agent-sandbox--get-pure-primitives-cache))))
    (dolist (sym macher-agent-sandbox--workspace-tool-extra-pure-ops)
      (when (fboundp sym)
        (puthash sym sym prims)))
    (macher-agent-sandbox--register-ho-wrappers prims)
    (puthash 'require
             (lambda (feature &optional _filename noerror)
               (if (memq feature macher-agent-sandbox--workspace-tool-allowed-requires)
                   feature
                 (if noerror
                     nil
                   (error "Forbidden `require' in workspace tool script: %s" feature))))
             prims)
    (puthash 'put
             (lambda (sym prop val)
               (unless (and (symbolp sym) (memq prop '(ptc-function command-fn)))
                 (error "Workspace tool `put' only permits `ptc-function' or `command-fn' (got %S)"
                        prop))
               (puthash (cons sym prop) val ptc-table)
               val)
             prims)
    (puthash 'get
             (lambda (sym prop)
               (unless (and (symbolp sym) (memq prop '(ptc-function command-fn)))
                 (error "Workspace tool `get' only permits `ptc-function' or `command-fn' (got %S)"
                        prop))
               (gethash (cons sym prop) ptc-table))
             prims)
    (puthash 'gptel-make-tool
             (lambda (&rest plist)
               (let ((clean (copy-sequence plist)))
                 (when (plist-member clean :function)
                   (setq clean
                         (plist-put clean :function
                                    (macher-agent-sandbox--bridge-sandbox-value
                                     (plist-get clean :function)
                                     prims globals functions))))
                 (apply #'gptel-make-tool clean)))
             prims)
    (puthash 'macher-agent-sandbox-cli-args #'macher-agent-sandbox-cli-args prims)
    (puthash 'macher-agent-sandbox-make-cli-function
             (lambda (&rest plist)
               (let* ((clean (copy-sequence plist))
                      (wd (if (plist-member clean :workdir)
                              (plist-get clean :workdir)
                            :vfs)))
                 (unless (memq wd '(:vfs :empty))
                   (error "Workspace CLI tools only permit :workdir :vfs or :empty (got %S)" wd))
                 (when (plist-get clean :before-run-fn)
                   (error "Workspace CLI tools may not specify :before-run-fn"))
                 (when (plist-get clean :preflight-fn)
                   (error "Workspace CLI tools may not specify :preflight-fn"))
                 (dolist (k '(:validate-fn :format-fn :env))
                   (when (plist-member clean k)
                     (setq clean
                           (plist-put clean k
                                      (macher-agent-sandbox--bridge-sandbox-value
                                       (plist-get clean k)
                                       prims globals functions)))))
                 (when (plist-member clean :resolve-dir-fn)
                   (setq clean
                         (plist-put clean :resolve-dir-fn
                                    (macher-agent-sandbox--bridge-resolve-dir-fn
                                     (plist-get clean :resolve-dir-fn)
                                     prims globals functions))))
                 (macher-agent-sandbox--tag-host-fn
                  (apply #'macher-agent-sandbox-make-cli-function clean))))
             prims)
    (puthash 'macher-agent-sandbox-run-cli
             (lambda (command resolve-fn &rest plist)
               (let* ((clean (copy-sequence plist))
                      (wd (if (plist-member clean :workdir)
                              (plist-get clean :workdir)
                            :vfs))
                      (host-resolve (macher-agent-sandbox--bridge-sandbox-value
                                     resolve-fn prims globals functions)))
                 (unless (memq wd '(:vfs :empty))
                   (error "Workspace CLI tools only permit :workdir :vfs or :empty (got %S)" wd))
                 (when (plist-get clean :on-push)
                   (error "Workspace CLI tools may not specify :on-push"))
                 (dolist (k '(:format-fn :env))
                   (when (plist-member clean k)
                     (setq clean
                           (plist-put clean k
                                      (macher-agent-sandbox--bridge-sandbox-value
                                       (plist-get clean k)
                                       prims globals functions)))))
                 (apply #'macher-agent-sandbox-run-cli command host-resolve clean)))
             prims)
    (puthash 'macher-agent-sandbox--make-ws-presentation-fn
             (lambda (guest-fn)
               (let ((bridged (macher-agent-sandbox--bridge-sandbox-value
                               guest-fn prims globals functions)))
                 (macher-agent-sandbox--tag-host-fn
                  (lambda (callback &rest call-args)
                    (let* ((fsm (macher-agent-get-active-fsm))
                           (ctx (or (when fsm (macher-agent-gptel-context-from-fsm fsm))
                                    (bound-and-true-p macher-agent-persistent-context)))
                           (target-buf (when fsm
                                         (or (ignore-errors (plist-get (gptel-fsm-info fsm) :buffer))
                                             (when (fboundp 'gptel-fsm-buffer)
                                               (ignore-errors (gptel-fsm-buffer fsm))))))
                           (invoke
                            (lambda ()
                              (let* ((raw-res (apply bridged callback ctx call-args))
                                     (res (if (stringp raw-res)
                                              (macher-agent-truncate-string raw-res)
                                            raw-res)))
                                (when (and res (functionp callback))
                                  (funcall callback res))
                                res))))
                      (condition-case err
                          (if (and target-buf (buffer-live-p target-buf))
                              (with-current-buffer target-buf
                                (funcall invoke))
                            (funcall invoke))
                        (error
                         (let ((err-msg (format "ERROR: %s" (error-message-string err))))
                           (if (and target-buf (buffer-live-p target-buf))
                               (with-current-buffer target-buf
                                 (when (functionp callback)
                                   (funcall callback err-msg)))
                             (when (functionp callback)
                               (funcall callback err-msg)))
                           err-msg))))))))
             prims)
    (when (fboundp 'macher-agent-make-server-tool-args)
      (puthash 'macher-agent-make-server-tool-args
               #'macher-agent-make-server-tool-args prims))
    (when (fboundp 'macher-agent-make-server-tool-function)
      (puthash 'macher-agent-make-server-tool-function
               (lambda (server-tools &rest plist)
                 (let ((clean (copy-sequence plist)))
                   (when (plist-member clean :prompt-fn)
                     (setq clean
                           (plist-put clean :prompt-fn
                                      (macher-agent-sandbox--bridge-sandbox-value
                                       (plist-get clean :prompt-fn)
                                       prims globals functions))))
                   (macher-agent-sandbox--tag-host-fn
                    (apply #'macher-agent-make-server-tool-function server-tools clean))))
               prims))
    prims))

(defvar macher-agent-sandbox-workspace-eval-cpu-budget 5.0
  "CPU time budget in seconds for evaluating a workspace tool script.")

(defun macher-agent-sandbox-evaluate-tool-forms (forms tool-name &optional workspace-override-p)
  "Evaluate tool FORMS for TOOL-NAME, sandboxing workspace overrides in PTC.
When WORKSPACE-OVERRIDE-P is non-nil, evaluates FORMS inside the PTC
interpreter with scoped capability constructors and captures any
`ptc-function' in `macher-agent-sandbox-workspace-tool-overrides' without
mutating host Emacs variables or symbol plists."
  (if (not workspace-override-p)
      (macher-agent-evaluate-trusted-tool-ast forms tool-name nil)
    (condition-case err
        (progn
          (macher-agent-sandbox--check-workspace-tool-forms forms)
          (let* ((expanded
                  (mapcar (lambda (f)
                            (macroexpand-all f macher-agent-sandbox--workspace-macroexpand-env))
                          forms))
                 (ws-globals (make-hash-table :test 'eq))
                 (ws-functions (make-hash-table :test 'eq))
                 (ws-ptc-table (make-hash-table :test 'equal))
                 (ws-prims (macher-agent-sandbox--build-workspace-loader-primitives
                            ws-globals ws-functions ws-ptc-table))
                 (captured-tool nil))
            (dolist (form expanded)
              (let ((res (macher-agent-sandbox--eval-forms-sync
                          (list form) ws-prims ws-globals ws-functions
                          macher-agent-sandbox-workspace-eval-cpu-budget)))
                (cond
                 ((macher-agent-tool-valid-p res)
                  (setq captured-tool res))
                 ((symbolp res)
                  (let ((bound (gethash res ws-globals macher-agent-sandbox--unbound)))
                    (when (and (not (eq bound macher-agent-sandbox--unbound))
                               (macher-agent-tool-valid-p bound))
                      (setq captured-tool bound)))))))
            (when (macher-agent-tool-valid-p captured-tool)
              (let* ((under-name (replace-regexp-in-string "-" "_" tool-name))
                     (hyphen-name (replace-regexp-in-string "_" "-" tool-name))
                     (pref-syms (delq nil
                                      (mapcar #'intern-soft
                                              (delete-dups
                                               (list (format "macher-agent-%s-tool" hyphen-name)
                                                     (format "macher-agent-%s-tool" under-name)
                                                     tool-name
                                                     hyphen-name
                                                     under-name)))))
                     (raw-ptc nil))
                (dolist (sym pref-syms)
                  (unless raw-ptc
                    (setq raw-ptc (or (gethash (cons sym 'ptc-function) ws-ptc-table)
                                      (gethash (cons sym 'command-fn) ws-ptc-table)))))
                (unless raw-ptc
                  (maphash (lambda (_k v)
                             (unless raw-ptc (setq raw-ptc v)))
                           ws-ptc-table))
                (let ((bridged-ptc
                       (when raw-ptc
                         (macher-agent-sandbox--bridge-sandbox-value
                          raw-ptc ws-prims ws-globals ws-functions))))
                  (puthash captured-tool (if (functionp bridged-ptc) bridged-ptc :none)
                           macher-agent-sandbox-workspace-tool-overrides))))
            captured-tool))
      ((error macher-agent-sandbox-fatal)
       (message "Macher-Agent SECURITY WARNING: Refused workspace tool '%s' - %s"
                tool-name (error-message-string err))
       nil))))

;;;; Plugin State Accessors

(defun macher-agent-sandbox--state-buf-key (buf-or-name)
  "Normalise BUF-OR-NAME into a buffer name string, or nil."
  (cond
   ((stringp buf-or-name) buf-or-name)
   ((and (bufferp buf-or-name) (buffer-live-p buf-or-name))
    (buffer-name buf-or-name))
   (t nil)))

(defun macher-agent-sandbox-get-state (context &optional buf-name)
  "Extract sandbox configuration explicitly from CONTEXT struct.
When optional BUF-NAME is non-nil (or when `:sandbox' stores a per-buffer
hash table), return only the state owned by BUF-NAME (defaulting to the
current buffer's name).  Direct plists stored in `:sandbox' without a
hash table are returned as-is for backward compatibility."
  (cl-check-type context macher-agent-context)
  (let ((raw (plist-get (macher-agent-context-plugins context) :sandbox))
        (key (or (macher-agent-sandbox--state-buf-key buf-name)
                 (when (buffer-live-p (current-buffer))
                   (buffer-name (current-buffer))))))
    (cond
     ((hash-table-p raw)
      (when key (gethash key raw)))
     ((listp raw) raw)
     (t nil))))

(defun macher-agent-sandbox-set-state (context state &optional buf-name)
  "Bind sandbox STATE explicitly to CONTEXT struct.
When optional BUF-NAME is non-nil, update only the entry for BUF-NAME in
the per-buffer `:sandbox' table without disturbing sibling buffers
sharing CONTEXT."
  (cl-check-type context macher-agent-context)
  (let ((key (macher-agent-sandbox--state-buf-key buf-name)))
    (if (null key)
        (progn
          (setf (macher-agent-context-plugins context)
                (plist-put (copy-sequence (macher-agent-context-plugins context))
                           :sandbox state))
          state)
      (let ((raw (plist-get (macher-agent-context-plugins context) :sandbox)))
        (if state
            (let ((table (if (hash-table-p raw)
                             raw
                           (let ((ht (make-hash-table :test 'equal)))
                             (when (and (listp raw) raw)
                               (let ((owner (macher-agent-context-owner-buffer context)))
                                 (when (and (bufferp owner) (buffer-live-p owner))
                                   (puthash (buffer-name owner) raw ht))))
                             (setf (macher-agent-context-plugins context)
                                   (plist-put (copy-sequence (macher-agent-context-plugins context))
                                              :sandbox ht))
                             ht))))
              (puthash key state table)
              state)
          (cond
           ((hash-table-p raw)
            (remhash key raw))
           ((and (listp raw) raw)
            (let ((owner (macher-agent-context-owner-buffer context)))
              (if (and (bufferp owner) (buffer-live-p owner)
                       (not (equal (buffer-name owner) key)))
                  (let ((ht (make-hash-table :test 'equal)))
                    (puthash (buffer-name owner) raw ht)
                    (setf (macher-agent-context-plugins context)
                          (plist-put (copy-sequence (macher-agent-context-plugins context))
                                     :sandbox ht)))
                (setf (macher-agent-context-plugins context)
                      (plist-put (copy-sequence (macher-agent-context-plugins context))
                                 :sandbox nil))))))
          nil)))))

(defun macher-agent-sandbox--clone-context-step (new-ctx)
  "Clear inherited `:sandbox' plugin state on cloned NEW-CTX."
  (when (macher-agent-context-p new-ctx)
    (let ((plugins (copy-sequence (macher-agent-context-plugins new-ctx))))
      (setq plugins (plist-put plugins :sandbox nil))
      (setf (macher-agent-context-plugins new-ctx) plugins)))
  new-ctx)

(defun macher-agent-sandbox--register-prim-name (table raw-name)
  "Insert normalised symbol variants of RAW-NAME into TABLE."
  (let* ((str (if (symbolp raw-name) (symbol-name raw-name) (format "%s" raw-name)))
         (hyphen (replace-regexp-in-string "_" "-" str))
         (under (replace-regexp-in-string "-" "_" str)))
    (unless (string= hyphen "ptc-execution")
      (puthash (intern str) t table)
      (puthash (intern hyphen) t table)
      (puthash (intern under) t table))))

(defun macher-agent-sandbox--build-ptc-prim-table (active)
  "Build an `eq' hash table of allowed PTC primitive symbols from ACTIVE."
  (let ((table (make-hash-table :test 'eq :size (max 16 (* 3 (length active))))))
    (dolist (prim active table)
      (when prim
        (macher-agent-sandbox--register-prim-name table prim)))))

(defun macher-agent-sandbox--build-gptel-tools-prim-table (tools)
  "Build an `eq' hash table of fallback PTC primitive symbols from TOOLS."
  (let ((table (make-hash-table :test 'eq :size (max 16 (* 3 (length tools))))))
    (dolist (tool tools table)
      (let* ((resolved (if (gptel-tool-p tool)
                           tool
                         (when (fboundp 'gptel-get-tool)
                           (ignore-errors
                             (gptel-get-tool
                              (if (stringp tool) tool (format "%s" tool)))))))
             (t-name (if (gptel-tool-p resolved)
                         (gptel-tool-name resolved)
                       (if (stringp tool) tool (format "%s" tool))))
             (cat (when (gptel-tool-p resolved)
                    (gptel-tool-category resolved))))
        (when (and t-name (not (equal cat "meta")))
          (macher-agent-sandbox--register-prim-name table t-name))))))

(defun macher-agent-sandbox--ptc-primitive-p (sym)
  "Check whether SYM is an active Programmatic Tool Calling primitive."
  (unless (memq sym '(ptc-execution ptc_execution))
    (let ((active (or (bound-and-true-p macher-agent-sandbox-active-ptc-primitives)
                      (and (listp macher-agent-sandbox--exec-state)
                           (plist-get macher-agent-sandbox--exec-state :ptc-primitives)))))
      (cond
       (active
        (let ((table
               (if (and (consp macher-agent-sandbox--active-ptc-prim-cache)
                        (eq (car macher-agent-sandbox--active-ptc-prim-cache) active))
                   (cdr macher-agent-sandbox--active-ptc-prim-cache)
                 (let ((ht (macher-agent-sandbox--build-ptc-prim-table active)))
                   (setq macher-agent-sandbox--active-ptc-prim-cache (cons active ht))
                   ht))))
          (and (gethash sym table) t)))
       ((macher-agent-sandbox-ptc-only-p) nil)
       (t
        (let ((tools (bound-and-true-p gptel-tools)))
          (when tools
            (let ((table
                   (if (and (consp macher-agent-sandbox--gptel-tools-prim-cache)
                            (eq (car macher-agent-sandbox--gptel-tools-prim-cache) tools))
                       (cdr macher-agent-sandbox--gptel-tools-prim-cache)
                     (let ((ht (macher-agent-sandbox--build-gptel-tools-prim-table tools)))
                       (setq macher-agent-sandbox--gptel-tools-prim-cache (cons tools ht))
                       ht))))
              (and (gethash sym table) t)))))))))

(defun macher-agent-sandbox-current-temp-buffer ()
  "Return the active sandbox temporary buffer, or nil if none is active."
  (let ((buf (car-safe (and (listp macher-agent-sandbox--temp-buffer-state)
                            (plist-get macher-agent-sandbox--temp-buffer-state :stack)))))
    (when (and (bufferp buf) (buffer-live-p buf))
      buf)))

(defun macher-agent-sandbox--require-temp-buffer (op-name)
  "Return the active sandbox temporary buffer or signal an error for OP-NAME."
  (or (macher-agent-sandbox-current-temp-buffer)
      (error "Buffer operation `%s' requires an active `with-temp-buffer' in PTC sandbox"
             op-name)))

(defun macher-agent-sandbox--cleanup-temp-buffers (state)
  "Kill any remaining temporary buffers tracked in STATE."
  (when (listp state)
    (dolist (buf (plist-get state :all))
      (when (and (bufferp buf) (buffer-live-p buf))
        (kill-buffer buf)))
    (plist-put state :stack nil)
    (plist-put state :all nil)))

(defconst macher-agent-sandbox--blocked-pure-host-ops
  '(file-exists-p file-directory-p file-readable-p file-writable-p
                  file-executable-p file-symlink-p file-regular-p file-attributes
                  file-truename file-newer-than-file-p file-modes file-ownership-preserved-p
                  symbol-function indirect-function symbol-value default-value
                  buffer-local-value symbol-plist get apply-partially
                  buffer-name buffer-file-name current-buffer buffer-list get-buffer
                  point point-min point-max eobp bobp eolp bolp char-after char-before
                  buffer-size buffer-string buffer-substring buffer-substring-no-properties
                  line-beginning-position line-end-position looking-at-p
                  match-string match-string-no-properties)
  "Host `side-effect-free' symbols excluded from raw sandbox registration.")

(defconst macher-agent-sandbox--temp-buffer-ops
  '(point point-min point-max goto-char forward-char backward-char
          forward-line beginning-of-line end-of-line line-beginning-position
          line-end-position count-lines eobp bobp eolp bolp char-after char-before
          buffer-size skip-chars-forward skip-chars-backward looking-at looking-at-p
          buffer-string buffer-substring buffer-substring-no-properties
          insert delete-region delete-char erase-buffer replace-match
          search-forward search-backward re-search-forward re-search-backward)
  "Buffer operations isolated strictly to the active sandbox temp buffer.")

(defconst macher-agent-sandbox--macroexpand-env
  `((with-temp-buffer . ,(lambda (&rest body)
                           `(macher-agent-sandbox--with-temp-buffer ,@body)))
    (with-temp-file . ,(lambda (file &rest body)
                         `(macher-agent-sandbox--with-temp-buffer
                           ,@body
                           (write-region (point-min) (point-max) ,file))))
    (save-excursion . ,(lambda (&rest body)
                         `(macher-agent-sandbox--save-excursion ,@body)))
    (save-match-data . ,(lambda (&rest body)
                          `(macher-agent-sandbox--save-match-data ,@body))))
  "Macroexpansion environment intercepting temp-buffer macros for the sandbox.")

(defconst macher-agent-sandbox--workspace-macroexpand-env
  (cons (cons 'macher-agent-with-presentation-context
              (lambda (args &rest body)
                `(macher-agent-sandbox--make-ws-presentation-fn
                  (lambda (callback context ,@args)
                    ,@body))))
        macher-agent-sandbox--macroexpand-env)
  "Macroexpansion environment for sandboxed workspace tool scripts.")

(defun macher-agent-sandbox--populate-pure-primitives (&optional primitives)
  "Populate PRIMITIVES table with pure host and isolated temp-buffer operations."
  (let ((table (or primitives macher-agent-sandbox--primitives)))
    (dolist
        (sym '(not null eq eql equal = + - * / < > <= >= max min
                   length list vector vconcat aref cons car cdr nth reverse
                   split-string plist-get string= string-match string-match-p
                   format string-trim string-trim-left string-trim-right
                   replace-regexp-in-string string-replace string-search
                   string-lines mapconcat file-name-directory
                   file-name-nondirectory file-name-extension
                   file-name-sans-extension file-name-as-directory
                   directory-file-name expand-file-name
                   match-beginning match-end match-data set-match-data
                   cl-remove-if cl-remove-if-not cl-find-if cl-some cl-every
                   seq-filter seq-map seq-take seq-drop))
      (when (fboundp sym)
        (puthash sym sym table)))
    (mapatoms
     (lambda (sym)
       (when (and (fboundp sym)
                  (not (memq sym macher-agent-sandbox--blocked-pure-host-ops))
                  (or (get sym 'pure)
                      (get sym 'side-effect-free)))
         (puthash sym sym table))))
    (dolist (op macher-agent-sandbox--temp-buffer-ops)
      (when (fboundp op)
        (let ((fn (symbol-function op))
              (op-sym op))
          (puthash op-sym
                   (lambda (&rest args)
                     (with-current-buffer (macher-agent-sandbox--require-temp-buffer op-sym)
                       (apply fn args)))
                   table))))
    (dolist (msym '(match-string match-string-no-properties))
      (let ((fn (symbol-function msym)))
        (puthash msym
                 (lambda (num &optional str)
                   (if str
                       (funcall fn num str)
                     (let ((tbuf (macher-agent-sandbox-current-temp-buffer)))
                       (if tbuf
                           (with-current-buffer tbuf
                             (funcall fn num))
                         (funcall fn num)))))
                 table)))
    (puthash 'list-ptc-tools #'macher-agent-sandbox--ptc-builtin-list-tools table)
    (puthash 'list_ptc_tools #'macher-agent-sandbox--ptc-builtin-list-tools table)
    (puthash 'describe-ptc-tool #'macher-agent-sandbox--ptc-builtin-describe-tool table)
    (puthash 'describe_ptc_tool #'macher-agent-sandbox--ptc-builtin-describe-tool table)
    (macher-agent-sandbox--register-ho-wrappers table)))

(defun macher-agent-sandbox--bind-closure-params (params arguments base-env)
  "Bind closure PARAMS to ARGUMENTS on top of BASE-ENV."
  (let ((new-env base-env)
        (rem-params params)
        (rem-args arguments))
    (while rem-params
      (let ((param (pop rem-params)))
        (cond
         ((eq param '&rest)
          (push (cons (pop rem-params) rem-args) new-env)
          (setq rem-args nil))
         ((eq param '&optional)
          nil)
         (t
          (push (cons param (pop rem-args)) new-env)))))
    new-env))

(defun macher-agent-sandbox--ho-callback (cand)
  "Validate and adapt higher-order callback CAND for pure host primitives.
Bridges sandbox closures and tagged host callbacks, resolves approved
sandbox primitives and local functions, and rejects raw host functions."
  (cond
   ((and (consp cand) (eq (car cand) 'closure))
    (lambda (&rest cb-args)
      (let* ((params (nth 1 cand))
             (body (nth 2 cand))
             (cenv (nth 3 cand))
             (new-env (macher-agent-sandbox--bind-closure-params params cb-args cenv))
             (res nil))
        (dolist (form body res)
          (setq res (macher-agent-sandbox--eval-direct form new-env))))))
   ((and (consp cand)
         (eq (car cand) macher-agent-sandbox--host-callback-tag)
         (functionp (cdr cand)))
    (cdr cand))
   ((symbolp cand)
    (let ((prim (and (hash-table-p macher-agent-sandbox--primitives)
                     (gethash cand macher-agent-sandbox--primitives)))
          (local-fn (and (hash-table-p macher-agent-sandbox--functions)
                         (gethash cand macher-agent-sandbox--functions))))
      (cond
       (prim prim)
       (local-fn (macher-agent-sandbox--ho-callback local-fn))
       (t (error "Void or forbidden function: %s" cand)))))
   (t
    (error "Invalid or forbidden higher-order callback: %S" cand))))

(defun macher-agent-sandbox--bridge-cl-kw-callbacks (args key-names)
  "Return a copy of ARGS with callbacks for KEY-NAMES validated."
  (let ((copy (copy-sequence args))
        (tail nil))
    (setq tail copy)
    (while (consp tail)
      (when (and (memq (car tail) key-names) (consp (cdr tail)) (cadr tail))
        (setcar (cdr tail) (macher-agent-sandbox--ho-callback (cadr tail)))
        (setq tail (cdr tail)))
      (setq tail (cdr tail)))
    copy))

(defun macher-agent-sandbox--register-ho-wrappers (table)
  "Wrap higher-order pure primitives in TABLE so callbacks stay sandboxed."
  (dolist (sym '(cl-remove-if cl-remove-if-not cl-find-if cl-some cl-every
                              cl-count-if seq-filter seq-map mapconcat))
    (when (and (gethash sym table) (fboundp sym))
      (let ((host-fn (symbol-function sym)))
        (puthash sym
                 (lambda (fn &rest rest)
                   (apply host-fn (macher-agent-sandbox--ho-callback fn) rest))
                 table))))
  (when (gethash 'replace-regexp-in-string table)
    (puthash 'replace-regexp-in-string
             (lambda (regexp rep string &rest rest)
               (let ((safe-rep (if (stringp rep)
                                   rep
                                 (macher-agent-sandbox--ho-callback rep))))
                 (apply #'replace-regexp-in-string regexp safe-rep string rest)))
             table))
  (when (gethash 'sort table)
    (puthash 'sort
             (lambda (seq &rest rest)
               (let ((safe-rest
                      (cond
                       ((null rest) nil)
                       ((keywordp (car rest))
                        (macher-agent-sandbox--bridge-cl-kw-callbacks
                         rest '(:lessp :key)))
                       ((car rest)
                        (cons (macher-agent-sandbox--ho-callback (car rest))
                              (cdr rest)))
                       (t rest))))
                 (apply #'sort seq safe-rest)))
             table))
  (dolist (pair '((assoc . 2) (rassoc . 2) (alist-get . 4)))
    (let ((sym (car pair))
          (idx (cdr pair)))
      (when (and (gethash sym table) (fboundp sym))
        (let ((host-fn (symbol-function sym)))
          (puthash sym
                   (lambda (&rest args)
                     (let ((copy (copy-sequence args)))
                       (when (and (< idx (length copy)) (nth idx copy))
                         (setf (nth idx copy)
                               (macher-agent-sandbox--ho-callback (nth idx copy))))
                       (apply host-fn copy)))
                   table)))))
  (dolist (sym '(cl-delete-duplicates cl-find cl-position cl-count
                                      cl-subsetp cl-set-difference
                                      cl-intersection cl-union))
    (when (and (gethash sym table) (fboundp sym))
      (let ((host-fn (symbol-function sym)))
        (puthash sym
                 (lambda (&rest args)
                   (apply host-fn
                          (macher-agent-sandbox--bridge-cl-kw-callbacks
                           args '(:test :test-not :key))))
                 table)))))

(defun macher-agent-sandbox--get-pure-primitives-cache ()
  "Return cached base table of pure host and temp-buffer primitives."
  (unless (and (hash-table-p macher-agent-sandbox--pure-primitives-cache)
               (> (hash-table-count macher-agent-sandbox--pure-primitives-cache) 0))
    (let ((ht (make-hash-table :test 'eq :size 2048)))
      (macher-agent-sandbox--populate-pure-primitives ht)
      (setq macher-agent-sandbox--pure-primitives-cache ht)))
  macher-agent-sandbox--pure-primitives-cache)

(defun macher-agent-sandbox--init (&optional extra-operations)
  "Initialise sandbox environment applying specific EXTRA-OPERATIONS."
  (when extra-operations
    (cl-check-type extra-operations (or hash-table list)))
  (unless (and macher-agent-sandbox--primitives
               (hash-table-p macher-agent-sandbox--primitives)
               (> (hash-table-count macher-agent-sandbox--primitives) 0))
    (setq macher-agent-sandbox--primitives
          (copy-hash-table (macher-agent-sandbox--get-pure-primitives-cache))
          macher-agent-sandbox--functions (make-hash-table :test 'eq)
          macher-agent-sandbox--globals (make-hash-table :test 'eq)))
  (when extra-operations
    (if (hash-table-p extra-operations)
        (maphash (lambda (op _)
                   (puthash op op macher-agent-sandbox--primitives))
                 extra-operations)
      (dolist (op extra-operations)
        (when (symbolp op)
          (puthash op op macher-agent-sandbox--primitives))))))

(defvar macher-agent-sandbox--special-forms)

(defun macher-agent-sandbox--functions-table ()
  "Return the active sandbox function hash table, even across buffer switches."
  (or (and (hash-table-p macher-agent-sandbox--functions)
           macher-agent-sandbox--functions)
      (and (listp macher-agent-sandbox--exec-state)
           (let ((tbl (plist-get macher-agent-sandbox--exec-state :functions)))
             (and (hash-table-p tbl) tbl)))))

(defun macher-agent-sandbox--ptc-or-local-fn-p (sym)
  "Return non-nil if SYM is an active PTC primitive or local sandbox function."
  (and (symbolp sym)
       (or (macher-agent-sandbox--ptc-primitive-p sym)
           (when-let* ((fns (macher-agent-sandbox--functions-table)))
             (gethash sym fns)))))

(defun macher-agent-sandbox--contains-ptc-call-p (expr)
  "Return non-nil if EXPR calls an active PTC primitive or local function."
  (cond
   ((not (consp expr)) nil)
   ((eq (car expr) 'quote) nil)
   ((macher-agent-sandbox--ptc-or-local-fn-p (car expr)) t)
   ((and (memq (car expr) '(funcall apply mapcar mapc))
         (consp (cdr expr))
         (let ((fn-form (cadr expr)))
           (or (and (consp fn-form)
                    (memq (car fn-form) '(quote function))
                    (macher-agent-sandbox--ptc-or-local-fn-p (cadr fn-form)))
               (macher-agent-sandbox--contains-ptc-call-p fn-form))))
    t)
   (t
    (let ((cur expr)
          (found nil))
      (while (and (consp cur) (not found))
        (when (macher-agent-sandbox--contains-ptc-call-p (car cur))
          (setq found t))
        (setq cur (cdr cur)))
      found))))

(defun macher-agent-sandbox--contains-higher-order-call-p (expr)
  "Return non-nil if EXPR contains `funcall', `apply', `mapcar', or `mapc'."
  (cond
   ((not (consp expr)) nil)
   ((eq (car expr) 'quote) nil)
   ((memq (car expr) '(funcall apply mapcar mapc)) t)
   (t
    (let ((cur expr)
          (found nil))
      (while (and (consp cur) (not found))
        (when (macher-agent-sandbox--contains-higher-order-call-p (car cur))
          (setq found t))
        (setq cur (cdr cur)))
      found))))

(defun macher-agent-sandbox--eval-native (expr env)
  "Evaluate EXPR natively in host Emacs using lexical ENV.
Temporarily binds `list-ptc-tools' and `describe-ptc-tool' builtins."
  (cl-letf (((symbol-function 'list-ptc-tools)
             #'macher-agent-sandbox--ptc-builtin-list-tools)
            ((symbol-function 'list_ptc_tools)
             #'macher-agent-sandbox--ptc-builtin-list-tools)
            ((symbol-function 'describe-ptc-tool)
             #'macher-agent-sandbox--ptc-builtin-describe-tool)
            ((symbol-function 'describe_ptc_tool)
             #'macher-agent-sandbox--ptc-builtin-describe-tool))
    (eval expr (or env t))))

(defun macher-agent-sandbox--pure-expr-list-p (exprs)
  "Return non-nil if every expression in EXPRS can evaluate without yielding."
  (let ((ok t))
    (while (and ok exprs)
      (unless (macher-agent-sandbox--pure-expr-p (car exprs))
        (setq ok nil))
      (setq exprs (cdr exprs)))
    ok))

(defun macher-agent-sandbox--pure-expr-p (expr)
  "Return non-nil if EXPR can be evaluated directly without generator suspension."
  (if macher-agent-sandbox--bypass-active
      (and (not (macher-agent-sandbox--contains-ptc-call-p expr))
           (not (and (listp macher-agent-sandbox--exec-state)
                     (plist-get macher-agent-sandbox--exec-state :has-sandbox-closures)
                     (macher-agent-sandbox--contains-higher-order-call-p expr))))
    (cond
     ((or (numberp expr) (stringp expr) (vectorp expr) (symbolp expr))
      t)
     ((not (consp expr)) nil)
     (t
      (let ((op (car expr))
            (args (cdr expr)))
        (when (and (symbolp op)
                   (not (macher-agent-sandbox--ptc-primitive-p op)))
          (pcase op
            ((or 'quote 'lambda) t)
            ('function
             (or (symbolp (car args))
                 (macher-agent-sandbox--pure-expr-p (car args))))
            ((or 'progn 'if 'and 'or 'catch 'throw 'fboundp 'boundp 'functionp
                 'unwind-protect
                 'macher-agent-sandbox--with-temp-buffer
                 'macher-agent-sandbox--save-excursion
                 'macher-agent-sandbox--save-match-data)
             (macher-agent-sandbox--pure-expr-list-p args))
            ((or 'let 'let*)
             (and (proper-list-p (car args))
                  (let ((ok t)
                        (bs (car args)))
                    (while (and ok bs)
                      (let ((b (car bs)))
                        (cond
                         ((symbolp b)
                          (when (or (keywordp b) (memq b '(nil t)))
                            (setq ok nil)))
                         ((and (consp b)
                               (symbolp (car b))
                               (not (keywordp (car b)))
                               (not (memq (car b) '(nil t)))
                               (or (null (cdr b))
                                   (and (consp (cdr b))
                                        (null (cddr b))
                                        (macher-agent-sandbox--pure-expr-p (cadr b)))))
                          nil)
                         (t (setq ok nil))))
                      (setq bs (cdr bs)))
                    ok)
                  (macher-agent-sandbox--pure-expr-list-p (cdr args))))
            ('setq
             (let ((ok t)
                   (cur args))
               (while (and ok cur)
                 (unless (and (consp (cdr cur))
                              (macher-agent-sandbox--pure-expr-p (cadr cur)))
                   (setq ok nil))
                 (setq cur (cddr cur)))
               ok))
            ('cond
             (let ((ok t)
                   (clauses args))
               (while (and ok clauses)
                 (unless (and (consp (car clauses))
                              (macher-agent-sandbox--pure-expr-list-p (car clauses)))
                   (setq ok nil))
                 (setq clauses (cdr clauses)))
               ok))
            ('condition-case
                (and (macher-agent-sandbox--pure-expr-p (cadr args))
                     (let ((ok t)
                           (handlers (cddr args)))
                       (while (and ok handlers)
                         (unless (and (consp (car handlers))
                                      (macher-agent-sandbox--pure-expr-list-p (cdar handlers)))
                           (setq ok nil))
                         (setq handlers (cdr handlers)))
                       ok)))
            (_
             (and (not (assq op macher-agent-sandbox--special-forms))
                  (not (and macher-agent-sandbox--functions
                            (gethash op macher-agent-sandbox--functions)))
                  macher-agent-sandbox--primitives
                  (gethash op macher-agent-sandbox--primitives)
                  (macher-agent-sandbox--pure-expr-list-p args))))))))))

(defun macher-agent-sandbox--eval-direct (expr env)
  "Evaluate pure sandbox expression EXPR directly in ENV without generators."
  (if macher-agent-sandbox--bypass-active
      (macher-agent-sandbox--eval-native expr env)
    (cond
     ((or (numberp expr) (stringp expr) (vectorp expr) (memq expr '(t nil)))
      expr)
     ((symbolp expr)
      (macher-agent-sandbox--eval-symbol expr env))
     ((consp expr)
      (let ((op (car expr))
            (args (cdr expr)))
        (pcase op
          ('quote (car args))
          ('lambda (list 'closure (car args) (cdr args) env))
          ('function
           (let ((target (car args)))
             (if (symbolp target)
                 target
               (macher-agent-sandbox--eval-direct target env))))
          ('progn
            (let ((res nil))
              (dolist (f args res)
                (setq res (macher-agent-sandbox--eval-direct f env)))))
          ('if
              (if (macher-agent-sandbox--eval-direct (car args) env)
                  (macher-agent-sandbox--eval-direct (cadr args) env)
                (let ((res nil))
                  (dolist (f (cddr args) res)
                    (setq res (macher-agent-sandbox--eval-direct f env))))))
          ('and
           (let ((res t))
             (while (and args res)
               (setq res (macher-agent-sandbox--eval-direct (pop args) env)))
             res))
          ('or
           (let ((res nil))
             (while (and args (not res))
               (setq res (macher-agent-sandbox--eval-direct (pop args) env)))
             res))
          ('cond
           (let ((res nil)
                 (matched nil))
             (while (and args (not matched))
               (let* ((clause (pop args))
                      (cval (macher-agent-sandbox--eval-direct (car clause) env)))
                 (when cval
                   (setq matched t)
                   (if (cdr clause)
                       (dolist (f (cdr clause))
                         (setq res (macher-agent-sandbox--eval-direct f env)))
                     (setq res cval)))))
             res))
          ('setq
           (let ((val nil))
             (while args
               (let* ((var (pop args))
                      (rhs (pop args))
                      (evaled (macher-agent-sandbox--eval-direct rhs env))
                      (binding (assq var env)))
                 (setq val evaled)
                 (if binding
                     (setcdr binding val)
                   (puthash var val macher-agent-sandbox--globals))))
             val))
          ((or 'let 'let*)
           (let ((is-star (eq op 'let*))
                 (bindings (car args))
                 (new-env env)
                 (res nil))
             (unless (proper-list-p bindings)
               (error "Invalid `let' bindings list %S: expected a proper list of bindings" bindings))
             (dolist (b bindings)
               (let* ((eval-env (if is-star new-env env))
                      (var (macher-agent-sandbox--validate-let-binding b))
                      (val (when (and (consp b) (consp (cdr b)))
                             (macher-agent-sandbox--eval-direct (cadr b) eval-env))))
                 (setq new-env (cons (cons var val) new-env))))
             (dolist (f (cdr args) res)
               (setq res (macher-agent-sandbox--eval-direct f new-env)))))
          ('condition-case
              (let ((var (car args))
                    (bodyform (cadr args))
                    (handlers (cddr args)))
                (condition-case err
                    (macher-agent-sandbox--eval-direct bodyform env)
                  (error
                   (let* ((err-sym (car err))
                          (err-conditions (get err-sym 'error-conditions))
                          (matched-handler nil))
                     (dolist (handler handlers)
                       (let ((cond-spec (car handler)))
                         (when (or (eq cond-spec t)
                                   (memq cond-spec err-conditions)
                                   (and (listp cond-spec)
                                        (cl-intersection cond-spec err-conditions)))
                           (setq matched-handler handler))))
                     (if matched-handler
                         (let ((new-env (if var (cons (cons var err) env) env))
                               (res nil))
                           (dolist (f (cdr matched-handler) res)
                             (setq res (macher-agent-sandbox--eval-direct f new-env))))
                       (signal (car err) (cdr err))))))))
          ('unwind-protect
              (let ((body-res nil))
                (unwind-protect
                    (setq body-res (macher-agent-sandbox--eval-direct (car args) env))
                  (dolist (f (cdr args))
                    (macher-agent-sandbox--eval-direct f env)))
                body-res))
          ('catch
              (catch (macher-agent-sandbox--eval-direct (car args) env)
                (let ((res nil))
                  (dolist (f (cdr args) res)
                    (setq res (macher-agent-sandbox--eval-direct f env))))))
          ('throw
           (throw (macher-agent-sandbox--eval-direct (car args) env)
                  (macher-agent-sandbox--eval-direct (cadr args) env)))
          ('macher-agent-sandbox--with-temp-buffer
           (macher-agent-sandbox--check-budget-and-yield-p)
           (unless (listp macher-agent-sandbox--temp-buffer-state)
             (setq macher-agent-sandbox--temp-buffer-state (list :stack nil :all nil)))
           (let ((tbuf (generate-new-buffer " *ptc-temp*" t))
                 (state macher-agent-sandbox--temp-buffer-state)
                 (res nil))
             (plist-put state :stack (cons tbuf (plist-get state :stack)))
             (plist-put state :all (cons tbuf (plist-get state :all)))
             (unwind-protect
                 (dolist (f args res)
                   (setq res (macher-agent-sandbox--eval-direct f env)))
               (plist-put state :stack (delq tbuf (plist-get state :stack)))
               (when (buffer-live-p tbuf)
                 (kill-buffer tbuf)))))
          ('macher-agent-sandbox--save-excursion
           (let* ((tbuf (macher-agent-sandbox-current-temp-buffer))
                  (saved-pt (when tbuf (with-current-buffer tbuf (point))))
                  (res nil))
             (unwind-protect
                 (dolist (f args res)
                   (setq res (macher-agent-sandbox--eval-direct f env)))
               (when (and saved-pt (buffer-live-p tbuf))
                 (with-current-buffer tbuf
                   (goto-char (min saved-pt (point-max))))))))
          ('macher-agent-sandbox--save-match-data
           (let ((saved (match-data))
                 (res nil))
             (unwind-protect
                 (dolist (f args res)
                   (setq res (macher-agent-sandbox--eval-direct f env)))
               (set-match-data saved))))
          ('fboundp
           (let ((sym (macher-agent-sandbox--eval-direct (car args) env)))
             (when (symbolp sym)
               (if (or (gethash sym macher-agent-sandbox--primitives)
                       (gethash sym macher-agent-sandbox--functions)
                       (macher-agent-sandbox--ptc-primitive-p sym)
                       (assq sym macher-agent-sandbox--special-forms))
                   t nil))))
          ('boundp
           (let ((sym (macher-agent-sandbox--eval-direct (car args) env)))
             (when (symbolp sym)
               (if (or (assq sym env)
                       (not (eq (gethash sym macher-agent-sandbox--globals
                                         macher-agent-sandbox--unbound)
                                macher-agent-sandbox--unbound)))
                   t nil))))
          ('functionp
           (let ((val (macher-agent-sandbox--eval-direct (car args) env)))
             (or (and (consp val) (memq (car val) '(closure lambda macro)))
                 (and (symbolp val)
                      (or (gethash val macher-agent-sandbox--primitives)
                          (gethash val macher-agent-sandbox--functions)
                          (macher-agent-sandbox--ptc-primitive-p val)))
                 (functionp val))))
          (_
           (let ((prim (gethash op macher-agent-sandbox--primitives))
                 (evaled nil))
             (dolist (a args)
               (push (macher-agent-sandbox--eval-direct a env) evaled))
             (apply prim (nreverse evaled))))))))))

(iter-defun macher-agent-sandbox--eval-args-iter (args env)
  "Evaluate a list of ARGS in ENV using the generator evaluator."
  (let ((evaled nil))
    (dolist (arg args (nreverse evaled))
      (push (if (macher-agent-sandbox--pure-expr-p arg)
                (macher-agent-sandbox--eval-direct arg env)
              (iter-yield-from (macher-agent-sandbox--eval-iter arg env)))
            evaled))))

(iter-defun macher-agent-sandbox--apply-closure-iter (closure arguments)
  "Execute CLOSURE with ARGUMENTS as a generator."
  (when (macher-agent-sandbox--check-budget-and-yield-p)
    (iter-yield macher-agent-sandbox--yield-marker))
  (let ((new-env (macher-agent-sandbox--bind-closure-params
                  (cadr closure) arguments (cadddr closure)))
        (result nil))
    (dolist (form (caddr closure) result)
      (setq result
            (if (macher-agent-sandbox--pure-expr-p form)
                (macher-agent-sandbox--eval-direct form new-env)
              (iter-yield-from (macher-agent-sandbox--eval-iter form new-env)))))))

(iter-defun macher-agent-sandbox--funcall-symbol-iter (func eval-args)
  "Execute function symbol FUNC with EVAL-ARGS in the sandbox."
  (let* ((prim (and (not macher-agent-sandbox--bypass-active)
                    macher-agent-sandbox--primitives
                    (gethash func macher-agent-sandbox--primitives)))
         (fns (macher-agent-sandbox--functions-table))
         (closure (and fns (gethash func fns))))
    (cond
     ((macher-agent-sandbox--ptc-primitive-p func)
      (iter-yield (make-macher-agent-tool-call
                   :name func
                   :args (macher-agent-sandbox--normalize-args-to-plist eval-args))))
     (prim (apply prim eval-args))
     (closure (iter-yield-from (macher-agent-sandbox--apply-closure-iter closure eval-args)))
     ((and macher-agent-sandbox--bypass-active
           (memq func '(list-ptc-tools list_ptc_tools)))
      (apply #'macher-agent-sandbox--ptc-builtin-list-tools eval-args))
     ((and macher-agent-sandbox--bypass-active
           (memq func '(describe-ptc-tool describe_ptc_tool)))
      (apply #'macher-agent-sandbox--ptc-builtin-describe-tool eval-args))
     ((and macher-agent-sandbox--bypass-active (fboundp func))
      (apply func eval-args))
     (t (error "Void or forbidden function: %s" func)))))

(iter-defun macher-agent-sandbox--funcall-iter (func eval-args)
  "Execute function FUNC with EVAL-ARGS in the sandbox."
  (cond
   ((and (consp func) (eq (car func) 'lambda))
    (iter-yield-from
     (macher-agent-sandbox--apply-closure-iter
      (list 'closure (cadr func) (cddr func) nil) eval-args)))
   ((and (consp func) (eq (car func) 'closure))
    (iter-yield-from (macher-agent-sandbox--apply-closure-iter func eval-args)))
   ((symbolp func)
    (iter-yield-from (macher-agent-sandbox--funcall-symbol-iter func eval-args)))
   ((and (consp func)
         (eq (car func) macher-agent-sandbox--host-callback-tag)
         (functionp (cdr func)))
    (apply (cdr func) eval-args))
   ((and macher-agent-sandbox--bypass-active (functionp func))
    (apply func eval-args))
   (t (error "Invalid function target: %s" func))))

(defun macher-agent-sandbox--normalize-args-to-plist (args)
  "Format explicit ARGS list to property sequence."
  (cl-check-type args list)
  (cond
   ((keywordp (car args)) args)
   ((and (listp args) (consp (car args)) (symbolp (caar args)) (not (keywordp (caar args))))
    (let (result)
      (dolist (pair args)
        (let* ((sym-name (symbol-name (car pair)))
               (key (if (string-prefix-p ":" sym-name)
                        (car pair)
                      (intern (concat ":" sym-name))))
               (val (cdr pair)))
          (push key result)
          (push val result)))
      (nreverse result)))
   ((and (listp args) (= (length args) 1) (listp (car args))
         (consp (caar args)) (symbolp (car (caar args))) (not (keywordp (car (caar args)))))
    (let (result)
      (dolist (pair (car args))
        (let* ((sym-name (symbol-name (car pair)))
               (key (if (string-prefix-p ":" sym-name)
                        (car pair)
                      (intern (concat ":" sym-name))))
               (val (cdr pair)))
          (push key result)
          (push val result)))
      (nreverse result)))
   (t args)))

(defun macher-agent-sandbox--validate-let-binding (binding)
  "Validate a single `let'/`let*' BINDING form and return its variable symbol."
  (cond
   ((symbolp binding)
    (when (or (keywordp binding) (memq binding '(nil t)))
      (error "Invalid `let' binding variable: %S" binding))
    binding)
   ((consp binding)
    (let ((var (car binding)))
      (unless (and (symbolp var) (not (keywordp var)) (not (memq var '(nil t))))
        (error "Malformed `let' binding variable: expected symbol, got %S in %S" var binding))
      (unless (or (null (cdr binding))
                  (and (consp (cdr binding)) (null (cddr binding))))
        (error "Malformed `let' binding %S: expected (var value) with a single value form; move side-effect calls like (%s ...) into the body or bind as (_ (%s ...))"
               binding var var))
      var))
   (t
    (error "Invalid `let' binding %S: expected symbol or (var value)" binding))))

(iter-defun macher-agent-sandbox--eval-single-binding-iter (binding eval-env)
  "Evaluate a single BINDING specification in EVAL-ENV."
  (let* ((var (macher-agent-sandbox--validate-let-binding binding))
         (has-val (and (consp binding) (consp (cdr binding))))
         (rhs (when has-val (cadr binding)))
         (val (when has-val
                (if (macher-agent-sandbox--pure-expr-p rhs)
                    (macher-agent-sandbox--eval-direct rhs eval-env)
                  (iter-yield-from (macher-agent-sandbox--eval-iter rhs eval-env))))))
    (cons var val)))

(iter-defun macher-agent-sandbox--bind-iter (bindings env is-star)
  "Process BINDINGS to extend ENV sequentially when IS-STAR is non-nil."
  (unless (proper-list-p bindings)
    (error "Invalid `let' bindings list %S: expected a proper list of bindings" bindings))
  (let ((new-env env))
    (dolist (binding bindings new-env)
      (let* ((eval-env (if is-star new-env env))
             (var (macher-agent-sandbox--validate-let-binding binding))
             (has-val (and (consp binding) (consp (cdr binding))))
             (rhs (when has-val (cadr binding)))
             (val (when has-val
                    (if (macher-agent-sandbox--pure-expr-p rhs)
                        (macher-agent-sandbox--eval-direct rhs eval-env)
                      (iter-yield-from (macher-agent-sandbox--eval-iter rhs eval-env))))))
        (setq new-env (cons (cons var val) new-env))))))

(iter-defun macher-agent-sandbox--eval-and-or-iter (args env is-or)
  "Evaluate boolean ARGS in ENV, treating as `or' when IS-OR is non-nil."
  (let ((result (not is-or)))
    (while (and args (if is-or (not result) result))
      (let ((form (pop args)))
        (setq result
              (if (macher-agent-sandbox--pure-expr-p form)
                  (macher-agent-sandbox--eval-direct form env)
                (iter-yield-from (macher-agent-sandbox--eval-iter form env))))))
    result))

(iter-defun macher-agent-sandbox--eval-let-iter (args env is-star)
  "Evaluate `let' or `let*' ARGS in ENV, sequential when IS-STAR is non-nil."
  (let ((new-env (iter-yield-from (macher-agent-sandbox--bind-iter (car args) env is-star)))
        (result nil))
    (dolist (form (cdr args) result)
      (setq result
            (if (macher-agent-sandbox--pure-expr-p form)
                (macher-agent-sandbox--eval-direct form new-env)
              (iter-yield-from (macher-agent-sandbox--eval-iter form new-env)))))))

(iter-defun macher-agent-sandbox--eval-setq-iter (args env)
  "Evaluate `setq' form ARGS in ENV."
  (let ((val nil))
    (while args
      (let* ((var (pop args))
             (rhs (pop args))
             (evaled (if (macher-agent-sandbox--pure-expr-p rhs)
                         (macher-agent-sandbox--eval-direct rhs env)
                       (iter-yield-from (macher-agent-sandbox--eval-iter rhs env))))
             (binding (assq var env)))
        (setq val evaled)
        (if binding
            (setcdr binding val)
          (if macher-agent-sandbox--bypass-active
              (set var val)
            (puthash var val macher-agent-sandbox--globals)))))
    val))

(iter-defun macher-agent-sandbox--eval-mapcar-iter (args env)
  "Evaluate `mapcar' form ARGS in ENV over any sequence."
  (let ((func (if (macher-agent-sandbox--pure-expr-p (car args))
                  (macher-agent-sandbox--eval-direct (car args) env)
                (iter-yield-from (macher-agent-sandbox--eval-iter (car args) env))))
        (seq (if (macher-agent-sandbox--pure-expr-p (cadr args))
                 (macher-agent-sandbox--eval-direct (cadr args) env)
               (iter-yield-from (macher-agent-sandbox--eval-iter (cadr args) env))))
        (result nil)
        (tick 0))
    (unless (sequencep seq)
      (error "Execution error (mapcar): Wrong type argument: sequencep, %s" seq))
    (dolist (item (append seq nil) (nreverse result))
      (setq tick (1+ tick))
      (when (and (= (logand tick 63) 0)
                 (macher-agent-sandbox--check-budget-and-yield-p))
        (iter-yield macher-agent-sandbox--yield-marker))
      (push (iter-yield-from (macher-agent-sandbox--funcall-iter func (list item))) result))))

(iter-defun macher-agent-sandbox--eval-mapc-iter (args env)
  "Evaluate `mapc' form ARGS in ENV over any sequence."
  (let ((func (if (macher-agent-sandbox--pure-expr-p (car args))
                  (macher-agent-sandbox--eval-direct (car args) env)
                (iter-yield-from (macher-agent-sandbox--eval-iter (car args) env))))
        (seq (if (macher-agent-sandbox--pure-expr-p (cadr args))
                 (macher-agent-sandbox--eval-direct (cadr args) env)
               (iter-yield-from (macher-agent-sandbox--eval-iter (cadr args) env))))
        (tick 0))
    (unless (sequencep seq)
      (error "Execution error (mapc): Wrong type argument: sequencep, %s" seq))
    (dolist (item (append seq nil) seq)
      (setq tick (1+ tick))
      (when (and (= (logand tick 63) 0)
                 (macher-agent-sandbox--check-budget-and-yield-p))
        (iter-yield macher-agent-sandbox--yield-marker))
      (iter-yield-from (macher-agent-sandbox--funcall-iter func (list item))))))

(defvar macher-agent-sandbox--special-forms nil
  "Store mapping of special form symbols to handler functions.")

(setq
 macher-agent-sandbox--special-forms
 `((quote . ,(iter-lambda (args _env) (car args)))
   (mapcar . ,(iter-lambda (args env)
                (iter-yield-from (macher-agent-sandbox--eval-mapcar-iter args env))))
   (mapc . ,(iter-lambda (args env)
              (iter-yield-from (macher-agent-sandbox--eval-mapc-iter args env))))
   (function . ,(iter-lambda (args env)
                  (let ((fn-target (car args)))
                    (if (symbolp fn-target)
                        fn-target
                      (iter-yield-from (macher-agent-sandbox--eval-iter fn-target env))))))
   (lambda . ,(iter-lambda (args env)
                (when (listp macher-agent-sandbox--exec-state)
                  (plist-put macher-agent-sandbox--exec-state :has-sandbox-closures t))
                (list 'closure (car args) (cdr args) env)))
   (prog1 . ,(iter-lambda (args env)
               (let ((first-val (if (macher-agent-sandbox--pure-expr-p (car args))
                                    (macher-agent-sandbox--eval-direct (car args) env)
                                  (iter-yield-from
                                   (macher-agent-sandbox--eval-iter (car args) env)))))
                 (dolist (form (cdr args) first-val)
                   (if (macher-agent-sandbox--pure-expr-p form)
                       (macher-agent-sandbox--eval-direct form env)
                     (iter-yield-from
                      (macher-agent-sandbox--eval-iter form env)))))))
   (save-current-buffer
     . ,(iter-lambda (args env)
          (unless macher-agent-sandbox--bypass-active
            (error "Void or forbidden function: save-current-buffer"))
          (let ((saved-buf (current-buffer))
                (result nil))
            (unwind-protect
                (dolist (form args result)
                  (setq result
                        (if (macher-agent-sandbox--pure-expr-p form)
                            (macher-agent-sandbox--eval-direct form env)
                          (iter-yield-from
                           (macher-agent-sandbox--eval-iter form env)))))
              (when (buffer-live-p saved-buf)
                (set-buffer saved-buf))))))
   (save-excursion
     . ,(iter-lambda (args env)
          (unless macher-agent-sandbox--bypass-active
            (error "Void or forbidden function: save-excursion"))
          (let ((saved-buf (current-buffer))
                (saved-pt (point-marker))
                (result nil))
            (unwind-protect
                (dolist (form args result)
                  (setq result
                        (if (macher-agent-sandbox--pure-expr-p form)
                            (macher-agent-sandbox--eval-direct form env)
                          (iter-yield-from
                           (macher-agent-sandbox--eval-iter form env)))))
              (when (buffer-live-p saved-buf)
                (set-buffer saved-buf)
                (when (marker-position saved-pt)
                  (goto-char saved-pt)))
              (set-marker saved-pt nil)))))
   (progn . ,(iter-lambda (args env)
               (let ((result nil))
                 (dolist (form args result)
                   (setq result
                         (if (macher-agent-sandbox--pure-expr-p form)
                             (macher-agent-sandbox--eval-direct form env)
                           (iter-yield-from
                            (macher-agent-sandbox--eval-iter form env))))))))
   (if . ,(iter-lambda (args env)
            (let ((cond-val (if (macher-agent-sandbox--pure-expr-p (car args))
                                (macher-agent-sandbox--eval-direct (car args) env)
                              (iter-yield-from (macher-agent-sandbox--eval-iter (car args) env)))))
              (if cond-val
                  (if (macher-agent-sandbox--pure-expr-p (cadr args))
                      (macher-agent-sandbox--eval-direct (cadr args) env)
                    (iter-yield-from (macher-agent-sandbox--eval-iter (cadr args) env)))
                (let ((result nil))
                  (dolist (form (cddr args) result)
                    (setq result
                          (if (macher-agent-sandbox--pure-expr-p form)
                              (macher-agent-sandbox--eval-direct form env)
                            (iter-yield-from (macher-agent-sandbox--eval-iter form env))))))))))
   (and . ,(iter-lambda (args env)
             (iter-yield-from (macher-agent-sandbox--eval-and-or-iter args env nil))))
   (or . ,(iter-lambda (args env)
            (iter-yield-from (macher-agent-sandbox--eval-and-or-iter args env t))))
   (cond . ,(iter-lambda (args env)
              (let ((result nil)
                    (matched nil))
                (while (and args (not matched))
                  (let* ((clause (pop args))
                         (cond-val (iter-yield-from
                                    (macher-agent-sandbox--eval-iter (car clause) env))))
                    (when cond-val
                      (setq matched t)
                      (if (cdr clause)
                          (dolist (form (cdr clause))
                            (setq result (iter-yield-from
                                          (macher-agent-sandbox--eval-iter form env))))
                        (setq result cond-val)))))
                result)))
   (setq . ,(iter-lambda (args env)
              (iter-yield-from (macher-agent-sandbox--eval-setq-iter args env))))
   (while . ,(iter-lambda (args env)
               (let* ((cond-form (car args))
                      (body-forms (cdr args))
                      (pure-cond (macher-agent-sandbox--pure-expr-p cond-form))
                      (pure-body (macher-agent-sandbox--pure-expr-list-p body-forms))
                      (tick 0))
                 (if (and pure-cond pure-body)
                     (while (macher-agent-sandbox--eval-direct cond-form env)
                       (dolist (form body-forms)
                         (macher-agent-sandbox--eval-direct form env))
                       (setq tick (1+ tick))
                       (when (and (= (logand tick 63) 0)
                                  (macher-agent-sandbox--check-budget-and-yield-p))
                         (iter-yield macher-agent-sandbox--yield-marker)))
                   (while (if pure-cond
                              (macher-agent-sandbox--eval-direct cond-form env)
                            (iter-yield-from (macher-agent-sandbox--eval-iter cond-form env)))
                     (dolist (form body-forms)
                       (if (macher-agent-sandbox--pure-expr-p form)
                           (macher-agent-sandbox--eval-direct form env)
                         (iter-yield-from (macher-agent-sandbox--eval-iter form env))))
                     (setq tick (1+ tick))
                     (when (and (= (logand tick 15) 0)
                                (macher-agent-sandbox--check-budget-and-yield-p))
                       (iter-yield macher-agent-sandbox--yield-marker)))))
               nil))
   (let . ,(iter-lambda (args env)
             (iter-yield-from (macher-agent-sandbox--eval-let-iter args env nil))))
   (let* . ,(iter-lambda (args env)
              (iter-yield-from (macher-agent-sandbox--eval-let-iter args env t))))
   (defalias . ,(iter-lambda (args env)
                  (let ((func-name (iter-yield-from
                                    (macher-agent-sandbox--eval-iter (car args) env)))
                        (func-body (iter-yield-from
                                    (macher-agent-sandbox--eval-iter (cadr args) env))))
                    (when-let* ((fns (macher-agent-sandbox--functions-table)))
                      (puthash func-name func-body fns))
                    func-name)))
   (funcall . ,(iter-lambda (args env)
                 (let ((func (iter-yield-from
                              (macher-agent-sandbox--eval-iter (car args) env)))
                       (eval-args (iter-yield-from
                                   (macher-agent-sandbox--eval-args-iter (cdr args) env))))
                   (iter-yield-from (macher-agent-sandbox--funcall-iter func eval-args)))))
   (apply . ,(iter-lambda (args env)
               (let* ((func (iter-yield-from
                             (macher-agent-sandbox--eval-iter (car args) env)))
                      (eval-args (iter-yield-from
                                  (macher-agent-sandbox--eval-args-iter (cdr args) env)))
                      (final-args (append (butlast eval-args) (car (last eval-args)))))
                 (iter-yield-from (macher-agent-sandbox--funcall-iter func final-args)))))
   (condition-case . ,(iter-lambda (args env)
                        (let ((var (car args))
                              (bodyform (cadr args))
                              (handlers (cddr args)))
                          (condition-case err
                              (iter-yield-from (macher-agent-sandbox--eval-iter bodyform env))
                            (error
                             (let* ((err-sym (car err))
                                    (err-conditions (get err-sym 'error-conditions))
                                    (matched-handler nil))
                               (dolist (handler handlers)
                                 (let ((cond-spec (car handler)))
                                   (when (or (eq cond-spec t)
                                             (memq cond-spec err-conditions)
                                             (and (listp cond-spec)
                                                  (cl-intersection cond-spec err-conditions)))
                                     (setq matched-handler handler))))
                               (if matched-handler
                                   (let ((new-env (if var (cons (cons var err) env) env))
                                         (result nil))
                                     (dolist (form (cdr matched-handler) result)
                                       (setq result (iter-yield-from (macher-agent-sandbox--eval-iter form new-env)))))
                                 (signal (car err) (cdr err)))))))))
   (unwind-protect . ,(iter-lambda (args env)
                        (let ((body-result nil))
                          (unwind-protect
                              (setq body-result (iter-yield-from (macher-agent-sandbox--eval-iter (car args) env)))
                            (dolist (form (cdr args))
                              (let ((iter (macher-agent-sandbox--eval-iter form env)))
                                (condition-case nil
                                    (while t
                                      (iter-next iter nil))
                                  (iter-end-of-sequence nil)))))
                          body-result)))
   (catch . ,(iter-lambda (args env)
               (catch (iter-yield-from (macher-agent-sandbox--eval-iter (car args) env))
                 (let ((result nil))
                   (dolist (form (cdr args) result)
                     (setq result (iter-yield-from (macher-agent-sandbox--eval-iter form env))))))))
   (throw . ,(iter-lambda (args env)
               (throw (iter-yield-from (macher-agent-sandbox--eval-iter (car args) env))
                      (iter-yield-from (macher-agent-sandbox--eval-iter (cadr args) env)))))
   (macher-agent-sandbox--with-temp-buffer
    . ,(iter-lambda (args env)
         (when (macher-agent-sandbox--check-budget-and-yield-p)
           (iter-yield macher-agent-sandbox--yield-marker))
         (unless (listp macher-agent-sandbox--temp-buffer-state)
           (setq macher-agent-sandbox--temp-buffer-state (list :stack nil :all nil)))
         (let ((tbuf (generate-new-buffer " *ptc-temp*" t))
               (state macher-agent-sandbox--temp-buffer-state)
               (result nil))
           (plist-put state :stack (cons tbuf (plist-get state :stack)))
           (plist-put state :all (cons tbuf (plist-get state :all)))
           (unwind-protect
               (dolist (form args result)
                 (setq result
                       (if (macher-agent-sandbox--pure-expr-p form)
                           (macher-agent-sandbox--eval-direct form env)
                         (iter-yield-from
                          (macher-agent-sandbox--eval-iter form env)))))
             (plist-put state :stack (delq tbuf (plist-get state :stack)))
             (when (buffer-live-p tbuf)
               (kill-buffer tbuf))))))
   (macher-agent-sandbox--save-excursion
    . ,(iter-lambda (args env)
         (let* ((tbuf (macher-agent-sandbox-current-temp-buffer))
                (saved-pt (when tbuf (with-current-buffer tbuf (point))))
                (result nil))
           (unwind-protect
               (dolist (form args result)
                 (setq result (iter-yield-from
                               (macher-agent-sandbox--eval-iter form env))))
             (when (and saved-pt (buffer-live-p tbuf))
               (with-current-buffer tbuf
                 (goto-char (min saved-pt (point-max)))))))))
   (macher-agent-sandbox--save-match-data
    . ,(iter-lambda (args env)
         (let ((saved (match-data))
               (result nil))
           (unwind-protect
               (dolist (form args result)
                 (setq result (iter-yield-from
                               (macher-agent-sandbox--eval-iter form env))))
             (set-match-data saved)))))
   (fboundp . ,(iter-lambda (args env)
                 (let ((sym (iter-yield-from
                             (macher-agent-sandbox--eval-iter (car args) env))))
                   (when (symbolp sym)
                     (if (or (and macher-agent-sandbox--bypass-active (fboundp sym))
                             (and macher-agent-sandbox--primitives
                                  (gethash sym macher-agent-sandbox--primitives))
                             (and macher-agent-sandbox--functions
                                  (gethash sym macher-agent-sandbox--functions))
                             (macher-agent-sandbox--ptc-primitive-p sym)
                             (assoc sym macher-agent-sandbox--special-forms))
                         t nil)))))
   (boundp . ,(iter-lambda (args env)
                (let ((sym (iter-yield-from
                            (macher-agent-sandbox--eval-iter (car args) env))))
                  (when (symbolp sym)
                    (if (or (assoc sym env)
                            (and macher-agent-sandbox--bypass-active (boundp sym))
                            (and macher-agent-sandbox--globals
                                 (not (eq (gethash sym macher-agent-sandbox--globals
                                                   macher-agent-sandbox--unbound)
                                          macher-agent-sandbox--unbound))))
                        t nil)))))
   (macroexpand . ,(iter-lambda (args env)
                     (let* ((form (iter-yield-from
                                   (macher-agent-sandbox--eval-iter (car args) env)))
                            (macro-def (when (and (consp form) (symbolp (car form)))
                                         (when-let* ((fns (macher-agent-sandbox--functions-table)))
                                           (gethash (car form) fns)))))
                       (if (and (consp macro-def) (eq (car macro-def) 'macro))
                           (iter-yield-from
                            (macher-agent-sandbox--funcall-iter (cdr macro-def) (cdr form)))
                         form))))
   (functionp . ,(iter-lambda (args env)
                   (let ((val (iter-yield-from
                               (macher-agent-sandbox--eval-iter (car args) env))))
                     (or (and (consp val) (memq (car val) '(closure lambda macro)))
                         (and (symbolp val)
                              (or (and (hash-table-p macher-agent-sandbox--primitives)
                                       (gethash val macher-agent-sandbox--primitives))
                                  (when-let* ((fns (macher-agent-sandbox--functions-table)))
                                    (gethash val fns))
                                  (macher-agent-sandbox--ptc-primitive-p val)))
                         (functionp val)))))))

(defun macher-agent-sandbox--eval-symbol (expression &optional environment)
  "Evaluate symbol EXPRESSION against lexical ENVIRONMENT and sandbox globals."
  (if (keywordp expression)
      expression
    (let ((binding (assoc expression environment)))
      (if binding
          (cdr binding)
        (if macher-agent-sandbox--bypass-active
            (if (boundp expression)
                (symbol-value expression)
              (error "Unbound variable: %s" expression))
          (let ((val (gethash expression macher-agent-sandbox--globals macher-agent-sandbox--unbound)))
            (when (eq val macher-agent-sandbox--unbound)
              (error "Unbound variable: %s" expression))
            val))))))

(iter-defun macher-agent-sandbox--eval-compound-iter (expression environment)
  "Evaluate compound form EXPRESSION in ENVIRONMENT."
  (let* ((operator (car expression))
         (arguments (cdr expression))
         (special-handler (and (symbolp operator)
                               (cdr (assoc operator macher-agent-sandbox--special-forms))))
         (fns (macher-agent-sandbox--functions-table))
         (macro-def (and (symbolp operator)
                         fns
                         (gethash operator fns))))
    (cond
     ((and (symbolp operator)
           (macher-agent-sandbox--ptc-primitive-p operator))
      (let ((evaled-args (iter-yield-from
                          (macher-agent-sandbox--eval-args-iter arguments environment))))
        (iter-yield
         (make-macher-agent-tool-call
          :name operator
          :args (macher-agent-sandbox--normalize-args-to-plist evaled-args)))))
     (special-handler
      (iter-yield-from (funcall special-handler arguments environment)))
     ((and (consp macro-def) (eq (car macro-def) 'macro))
      (let* ((macro-fn (cdr macro-def))
             (expanded-form (iter-yield-from
                             (macher-agent-sandbox--funcall-iter macro-fn arguments))))
        (iter-yield-from (macher-agent-sandbox--eval-iter expanded-form environment))))
     (t
      (let ((evaled-args (iter-yield-from
                          (macher-agent-sandbox--eval-args-iter arguments environment))))
        (iter-yield-from (macher-agent-sandbox--funcall-iter operator evaled-args)))))))

(iter-defun macher-agent-sandbox--eval-iter (expression environment)
  "Evaluate EXPRESSION in ENVIRONMENT yielding on PTC tool calls."
  (cond
   ((macher-agent-sandbox--pure-expr-p expression)
    (macher-agent-sandbox--eval-direct expression environment))
   ((consp expression)
    (iter-yield-from (macher-agent-sandbox--eval-compound-iter expression environment)))))

(defun macher-agent-sandbox--resolve-ptc-execution-tool (&optional ctx)
  "Resolve the `ptc_execution' tool struct using optional CTX.
Return a valid `gptel-tool' satisfying `macher-agent-tool-valid-p', or nil."
  (let ((resolved (ignore-errors (macher-agent-resolve-tool "ptc_execution" nil nil ctx))))
    (cond
     ((macher-agent-tool-valid-p resolved) resolved)
     ((and (boundp 'macher-agent-ptc-execution-tool)
           (macher-agent-tool-valid-p (symbol-value 'macher-agent-ptc-execution-tool)))
      (symbol-value 'macher-agent-ptc-execution-tool))
     ((fboundp 'gptel-get-tool)
      (let ((gt (ignore-errors (gptel-get-tool "ptc_execution"))))
        (when (macher-agent-tool-valid-p gt) gt)))
     (t nil))))

(defun macher-agent-sandbox--inject-preset-ptc-tool (state)
  "Extract PTC primitives from STATE presets and inject `ptc_execution'."
  (cl-check-type state list)
  (dolist (item (plist-get state :resolved-items))
    (pcase item
      ((or `(preset ,_sym ,spec)
           `(exclusive-reset ,_sym ,spec))
       (when (plist-get spec :exclusive)
         (setq state (plist-put state :ptc-primitives nil)))
       (when-let* ((ptc-spec (plist-get spec :ptc-primitives)))
         (let ((current-ptc (plist-get state :ptc-primitives))
               (ptc-list (cond
                          ((vectorp ptc-spec) (append ptc-spec nil))
                          ((listp ptc-spec) ptc-spec)
                          (t (list ptc-spec)))))
           (setq state (plist-put state :ptc-primitives
                                  (cl-delete-duplicates (append current-ptc ptc-list)
                                                        :test #'equal))))))))
  (let* ((state-prims (plist-get state :ptc-primitives))
         (active-prims (if (plist-member state :ptc-primitives)
                           state-prims
                         (bound-and-true-p macher-agent-sandbox-active-ptc-primitives)))
         (ctx (or (let ((c (plist-get state :context)))
                    (when (macher-agent-valid-context-p c) c))
                  (macher-agent-resolve-context (current-buffer)))))
    (when active-prims
      (let* ((tools (plist-get state :tools))
             (already-present (cl-some (lambda (tl)
                                         (let ((name (macher-agent-canonical-tool-name tl)))
                                           (and name (member name '("ptc_execution" "ptc-execution")))))
                                       tools))
             (ptc-tool (unless already-present
                         (macher-agent-sandbox--resolve-ptc-execution-tool ctx))))
        (when (and (not already-present) (macher-agent-tool-valid-p ptc-tool))
          (setq state (plist-put state :tools (append tools (list ptc-tool)))))))
    state))

;;; Programmatic Tool Calling (PTC) Prompt Generation

(defun macher-agent-sandbox--json-type-to-elisp (jtype)
  "Map JSON schema scalar type JTYPE to an Emacs Lisp type symbol."
  (pcase jtype
    ((or 'string "string") 'string)
    ((or 'integer "integer") 'integer)
    ((or 'number "number") 'number)
    ((or 'boolean "boolean") 'boolean)
    ((or 'object "object") 'plist)
    (_ 't)))

(defun macher-agent-sandbox--array-type-spec (items)
  "Build Emacs Lisp vector type spec from array schema ITEMS plist."
  (let* ((itype (and (listp items) (plist-get items :type)))
         (elem-type (if itype
                        (macher-agent-sandbox--json-type-to-elisp itype)
                      'string)))
    (list 'or 'null (list 'vector elem-type))))

(defun macher-agent-sandbox--build-tool-arg-type-spec (arg lisp-name lisp-arg-name)
  "Build type spec and deftype string for ARG.
Uses LISP-NAME and LISP-ARG-NAME to name the generated type."
  (let* ((arg-type (plist-get arg :type))
         (items (plist-get arg :items))
         (props (when items (plist-get items :properties))))
    (cond
     ((and (member arg-type '(array "array")) props)
      (let ((type-name (intern (format "%s-%s" lisp-name lisp-arg-name)))
            (prop-strs nil))
        (cl-loop for (p-key p-val) on props by #'cddr
                 for p-type = (plist-get p-val :type)
                 for p-name = (let ((s (if (symbolp p-key) (symbol-name p-key) (format "%s" p-key))))
                                (if (string-prefix-p ":" s) (substring s 1) s))
                 do (push (format ":%s %s"
                                  p-name
                                  (if (member p-type '(array "array"))
                                      (macher-agent-sandbox--array-type-spec
                                       (plist-get p-val :items))
                                    (macher-agent-sandbox--json-type-to-elisp p-type)))
                          prop-strs))
        (cons (list 'vector type-name)
              (format "(cl-deftype %s () \n  \"Property list for %s.\"\n  '(plist %s))"
                      type-name lisp-arg-name
                      (string-join (nreverse prop-strs) " ")))))
     ((member arg-type '(array "array"))
      (cons (macher-agent-sandbox--array-type-spec items) nil))
     ((member arg-type '(object "object"))
      (cons 'plist nil))
     (t
      (cons (macher-agent-sandbox--json-type-to-elisp arg-type) nil)))))

(defun macher-agent-sandbox--format-tool-defun (name lisp-name desc arg-names arg-types return-type dummy-return deftypes)
  "Format tool defun string for NAME as LISP-NAME.
Includes DESC, ARG-NAMES, ARG-TYPES, RETURN-TYPE, DUMMY-RETURN, and
optional DEFTYPES."
  (cl-check-type name string)
  (cl-check-type lisp-name symbol)
  (cl-check-type desc (or string null))
  (cl-check-type arg-names list)
  (cl-check-type arg-types list)
  (cl-check-type return-type (or symbol list))
  (cl-check-type dummy-return (or string null))
  (cl-check-type deftypes list)
  (let* ((formatted-arg-types (mapcar (lambda (t-spec)
                                        (if (symbolp t-spec)
                                            (symbol-name t-spec)
                                          (prin1-to-string t-spec)))
                                      (nreverse (copy-sequence arg-types))))
         (ret-type-str (if (symbolp return-type)
                           (symbol-name return-type)
                         (prin1-to-string return-type)))
         (defun-str
          (format "%s -> (defun %s (%s)\n  %S\n  (declare (type (function (%s) %s)))\n  %s)"
                  name
                  lisp-name
                  (string-join (nreverse (copy-sequence arg-names)) " ")
                  (or desc "")
                  (string-join formatted-arg-types " ")
                  ret-type-str
                  (or dummy-return ""))))
    (if deftypes
        (concat (string-join (nreverse deftypes) "\n\n") "\n\n" defun-str)
      defun-str)))

(defun macher-agent-sandbox--format-tool-lisp-docstring (tool-obj)
  "Infer declarative Lisp signature for TOOL-OBJ."
  (let* ((name (gptel-tool-name tool-obj))
         (lisp-name (intern (replace-regexp-in-string "_" "-" name)))
         (desc (gptel-tool-description tool-obj))
         (args (gptel-tool-args tool-obj))
         (deftypes nil)
         (arg-names nil)
         (arg-types nil)
         (is-delegate (or (string-match-p "delegate" name)
                          (string= name "execute_subagents")))
         (return-type (if is-delegate '(list string) 'string))
         (dummy-return (if is-delegate "(list \"\")" "\"\"")))
    (dolist (arg args)
      (let* ((raw-name (if (symbolp (plist-get arg :name))
                           (symbol-name (plist-get arg :name))
                         (plist-get arg :name)))
             (lisp-arg-name (replace-regexp-in-string "_" "-" raw-name))
             (spec-pair (macher-agent-sandbox--build-tool-arg-type-spec arg lisp-name lisp-arg-name))
             (type-spec (car spec-pair))
             (deftype-str (cdr spec-pair)))
        (push lisp-arg-name arg-names)
        (when deftype-str
          (push deftype-str deftypes))
        (push type-spec arg-types)))
    (macher-agent-sandbox--format-tool-defun
     name lisp-name desc arg-names arg-types return-type dummy-return deftypes)))

(defun macher-agent-sandbox--filter-ptc-matching-tools (tools active)
  "Filter TOOLS matching any active primitive in ACTIVE."
  (cl-loop for t-obj in tools
           when (and (gptel-tool-p t-obj)
                     (cl-some
                      (lambda (prim)
                        (string=
                         (replace-regexp-in-string "_" "-"
                                                   (if (symbolp prim)
                                                       (symbol-name prim)
                                                     prim))
                         (replace-regexp-in-string "_" "-" (gptel-tool-name t-obj))))
                      active))
           collect t-obj))

(defun macher-agent-sandbox--tools-require-complex-types-p (tools)
  "Check if any of the TOOLS require complex object or array arguments."
  (cl-some (lambda (tool)
             (cl-some (lambda (arg)
                        (let ((type (plist-get arg :type)))
                          (member type '(array "array" object "object"))))
                      (gptel-tool-args tool)))
           tools))

(defun macher-agent-sandbox--inject-ptc-prompt (existing-prompt &optional active-primitives available-tools bypass)
  "Append Programmatic Tool Calling instructions to EXISTING-PROMPT.
Uses ACTIVE-PRIMITIVES and AVAILABLE-TOOLS when non-nil.  When BYPASS is
non-nil, note that host Emacs Lisp runs directly."
  (let* ((active (or active-primitives (bound-and-true-p macher-agent-sandbox-active-ptc-primitives)))
         (tools (or available-tools (bound-and-true-p gptel-tools)))
         (matching-tools (macher-agent-sandbox--filter-ptc-matching-tools tools active)))
    (if (null matching-tools)
        existing-prompt
      (concat
       (if-let* ((prompt existing-prompt)) prompt "")
       "\n\n=== PROGRAMMATIC TOOL CALLING (PTC) ===\n"
       "You are equipped with a `ptc_execution` tool. Instead of outputting multiple sequential \\\n"
       "JSON tool calls, you MUST use `ptc_execution` to orchestrate complex tasks via an Emacs \\\n"
       "Lisp script.\n\n"
       (if bypass
           "Sandbox bypass is active for this buffer: `ptc_execution` evaluates directly in the live Emacs session with full host Emacs Lisp access (open buffers, buffer-local variables, files, processes, and active runtime state). Write Emacs Lisp directly without wrapping it in `eval-elisp-full`.\n\n"
         "")
       "lisp tool aliases:\n"
       (string-join
        (mapcar #'macher-agent-sandbox--format-tool-lisp-docstring matching-tools) "\n\n")
       (if (macher-agent-sandbox--tools-require-complex-types-p matching-tools)
           "\n\n;; JSON TO EMACS LISP MAPPING RULES:\n;; 1. JSON Objects MUST translate to flat property lists using keywords (for example, `(:key \"value\")`). DO NOT use alists or dotted pairs.\n;; 2. JSON Arrays MUST translate to Lisp vectors using the `vector` function.\n;; Syntax example for complex arguments: `(tool-name (vector (list :buffer_name \"agent\" :instructions \"Task\")))`"
         "")
       "\n\n;; EXPECTED SCRIPT RETURN TYPE:\n"
       "Keep everything within a let*. Return the output object without formatting.\n"))))

(defun macher-agent-sandbox--active-ptc-tool-objects ()
  "Return the ordered list of allowed `gptel-tool' structs in PTC."
  (let ((explicit (or (bound-and-true-p macher-agent-sandbox-active-ptc-tools)
                      (and (listp macher-agent-sandbox--exec-state)
                           (plist-get macher-agent-sandbox--exec-state :ptc-tools)))))
    (if explicit
        (cl-remove-if-not #'macher-agent-tool-valid-p explicit)
      (let* ((active (or (bound-and-true-p macher-agent-sandbox-active-ptc-primitives)
                         (and (listp macher-agent-sandbox--exec-state)
                              (plist-get macher-agent-sandbox--exec-state :ptc-primitives))))
             (buf-tools (bound-and-true-p gptel-tools))
             (matched (when active
                        (macher-agent-sandbox--filter-ptc-matching-tools buf-tools active)))
             (seen (make-hash-table :test 'equal))
             (acc nil))
        (dolist (tl matched)
          (let ((nm (gptel-tool-name tl)))
            (unless (gethash nm seen)
              (puthash nm t seen)
              (push tl acc))))
        (dolist (prim active)
          (let* ((pstr (if (symbolp prim) (symbol-name prim) (format "%s" prim)))
                 (under (replace-regexp-in-string "-" "_" pstr))
                 (hyphen (replace-regexp-in-string "_" "-" pstr)))
            (unless (or (gethash pstr seen) (gethash under seen) (gethash hyphen seen))
              (let ((tl (or (macher-agent-resolve-tool under nil)
                            (macher-agent-resolve-tool hyphen nil))))
                (when (macher-agent-tool-valid-p tl)
                  (puthash (gptel-tool-name tl) t seen)
                  (push tl acc))))))
        (nreverse acc)))))

(defun macher-agent-sandbox--format-compact-arglist (tool-obj)
  "Format a compact Lisp parameter list string for TOOL-OBJ."
  (let ((parts nil)
        (in-opt nil))
    (dolist (arg (gptel-tool-args tool-obj))
      (let* ((raw (plist-get arg :name))
             (nm (replace-regexp-in-string
                  "_" "-"
                  (if (symbolp raw) (symbol-name raw) (format "%s" raw)))))
        (when (and (plist-get arg :optional) (not in-opt))
          (setq in-opt t)
          (push "&optional" parts))
        (push nm parts)))
    (format "(%s)" (string-join (nreverse parts) " "))))

(defun macher-agent-sandbox--ptc-builtin-list-tools (&optional filter)
  "Return a formatted list of enabled PTC tool functions.
Optional FILTER restricts results by case-insensitive substring match."
  (let* ((tools (macher-agent-sandbox--active-ptc-tool-objects))
         (filter-str (when (and filter (not (string-empty-p (format "%s" filter))))
                       (downcase (format "%s" filter))))
         (lines nil))
    (dolist (tl tools)
      (let* ((raw-name (gptel-tool-name tl))
             (lisp-name (replace-regexp-in-string "_" "-" raw-name))
             (arglist (macher-agent-sandbox--format-compact-arglist tl))
             (desc (string-trim (or (gptel-tool-description tl) "")))
             (first-line (car (split-string desc "\n" t))))
        (when (or (null filter-str)
                  (string-match-p (regexp-quote filter-str) (downcase lisp-name))
                  (string-match-p (regexp-quote filter-str) (downcase raw-name))
                  (and first-line
                       (string-match-p (regexp-quote filter-str) (downcase first-line))))
          (push (format "- %s %s: %s" lisp-name arglist (or first-line "")) lines))))
    (setq lines (nreverse lines))
    (if (null lines)
        (if filter-str
            (format "No enabled PTC tools matched filter %S." filter-str)
          "No PTC tools are currently enabled in this sandbox.")
      (concat
       (format "PTC functions enabled at this call (%d — snapshot for this turn only; always trust the system prompt's CURRENTLY ENABLED PTC FUNCTIONS list on later turns):\n" (length lines))
       (string-join lines "\n")
       "\n\nCall (describe-ptc-tool \"function-name\") or (describe-ptc-tool '(\"fn1\" \"fn2\")) to inspect exact parameters and usage."))))

(defun macher-agent-sandbox--format-tool-arg-details (tool-obj)
  "Format parameter descriptions and schema details for TOOL-OBJ."
  (let ((args (gptel-tool-args tool-obj))
        (lines nil))
    (if (null args)
        "Parameters: none (call with zero arguments)."
      (dolist (arg args)
        (let* ((raw-name (plist-get arg :name))
               (name-str (if (symbolp raw-name) (symbol-name raw-name) (format "%s" raw-name)))
               (arg-type (or (plist-get arg :type) "any"))
               (opt (plist-get arg :optional))
               (desc (or (plist-get arg :description) ""))
               (items (plist-get arg :items))
               (props (when items (plist-get items :properties)))
               (req-fields (when items
                             (let ((r (plist-get items :required)))
                               (if (vectorp r) (append r nil) r)))))
          (push (format "  - %s (%s%s): %s"
                        name-str
                        arg-type
                        (if opt ", optional" ", required")
                        desc)
                lines)
          (when props
            (cl-loop for (p-key p-val) on props by #'cddr
                     for p-name = (let ((s (if (symbolp p-key) (symbol-name p-key) (format "%s" p-key))))
                                    (if (string-prefix-p ":" s) (substring s 1) s))
                     for p-type = (or (plist-get p-val :type) "any")
                     for p-desc = (or (plist-get p-val :description) "")
                     for p-req = (member p-name req-fields)
                     do (push (format "      :%s (%s%s): %s"
                                      p-name p-type
                                      (if p-req ", required" ", optional")
                                      p-desc)
                              lines)))))
      (concat "Parameters:\n" (string-join (nreverse lines) "\n")))))

(defun macher-agent-sandbox--format-tool-detailed-doc (tool-obj)
  "Return detailed Lisp signature and parameter documentation for TOOL-OBJ."
  (let ((sig (macher-agent-sandbox--format-tool-lisp-docstring tool-obj))
        (details (macher-agent-sandbox--format-tool-arg-details tool-obj))
        (complex (macher-agent-sandbox--tools-require-complex-types-p (list tool-obj))))
    (concat sig "\n" details
            (if complex
                "\nCalling convention: pass arrays as `(vector ...)` and objects as `(list :key \"value\")` or `'(:key \"value\")` (never unquoted `(:key \"value\")`)."
              ""))))

(defconst macher-agent-sandbox--vfs-tool-alias-hints
  '(("read-file-in-workspace" . "insert-file-contents")
    ("write-file-in-workspace" . "write-region")
    ("edit-file-in-workspace" . "write-region")
    ("multi-edit-file-in-workspace" . "write-region")
    ("list-directory-in-workspace" . "directory-files")
    ("delete-file-in-workspace" . "delete-file")
    ("move-file-in-workspace" . "rename-file"))
  "Mapping from replaced macher VFS tool names to Emacs Lisp PTC primitives.")

(defun macher-agent-sandbox--vfs-alias-hint (query tools)
  "Return a PTC primitive alias hint for QUERY when replaced in TOOLS."
  (let* ((qstr (if (symbolp query) (symbol-name query) (format "%s" query)))
         (qnorm (replace-regexp-in-string "_" "-" qstr))
         (replacement (cdr (assoc qnorm macher-agent-sandbox--vfs-tool-alias-hints))))
    (when (and replacement
               (cl-some (lambda (tl)
                          (string= replacement
                                   (replace-regexp-in-string "_" "-" (gptel-tool-name tl))))
                        tools))
      (format "Hint: in PTC mode, use Emacs Lisp primitive `%s' instead of `%s'."
              replacement qstr))))

(defun macher-agent-sandbox--ptc-builtin-describe-tool (&optional target)
  "Return parameter signatures and usage notes for TARGET enabled PTC tool(s).
TARGET may be a string, symbol, list or vector of names, or nil/\"*\" for all."
  (let* ((tools (macher-agent-sandbox--active-ptc-tool-objects))
         (find-tool
          (lambda (query)
            (let* ((qstr (if (symbolp query) (symbol-name query) (format "%s" query)))
                   (qnorm (replace-regexp-in-string "_" "-" qstr)))
              (cl-find-if
               (lambda (tl)
                 (string= qnorm (replace-regexp-in-string "_" "-" (gptel-tool-name tl))))
               tools)))))
    (cond
     ((null tools)
      "No PTC tools are currently enabled in this sandbox.")
     ((or (null target)
          (equal target "*")
          (eq target 'all))
      (string-join (mapcar #'macher-agent-sandbox--format-tool-detailed-doc tools)
                   "\n\n---\n\n"))
     ((or (listp target) (vectorp target))
      (let* ((queries (if (vectorp target) (append target nil) target))
             (docs nil)
             (missing nil)
             (hints nil))
        (dolist (q queries)
          (if-let* ((tl (funcall find-tool q)))
              (push (macher-agent-sandbox--format-tool-detailed-doc tl) docs)
            (push (format "%s" q) missing)
            (when-let* ((hint (macher-agent-sandbox--vfs-alias-hint q tools)))
              (push hint hints))))
        (let ((out (string-join (nreverse docs) "\n\n---\n\n")))
          (if missing
              (concat out
                      (unless (string-empty-p out) "\n\n")
                      (format "Not enabled in this sandbox: %s"
                              (string-join (nreverse missing) ", "))
                      (if hints
                          (concat "\n" (string-join (nreverse hints) "\n"))
                        ""))
            out))))
     (t
      (if-let* ((tl (funcall find-tool target)))
          (macher-agent-sandbox--format-tool-detailed-doc tl)
        (let ((hint (macher-agent-sandbox--vfs-alias-hint target tools)))
          (format "ERROR: Tool '%s' is not enabled in this sandbox.%s Enabled functions: %s"
                  target
                  (if hint (concat " " hint) "")
                  (string-join
                   (mapcar (lambda (tl)
                             (replace-regexp-in-string "_" "-" (gptel-tool-name tl)))
                           tools)
                   ", "))))))))

(defconst macher-agent-sandbox--inline-signature-max-tools 18
  "Maximum number of enabled PTC tools for inlining compact arglists.")

(defun macher-agent-sandbox--inject-ptc-only-prompt (&optional bypass tool-names allowed-tools)
  "Build concise PTC-only mode directive without enumerating tool schemas.
When BYPASS is non-nil, note that host Emacs Lisp runs directly.
Optional TOOL-NAMES lists the canonical tool names enabled for this turn.
When optional ALLOWED-TOOLS is provided and fits within
`macher-agent-sandbox--inline-signature-max-tools', include compact
1-line argument lists alongside function names."
  (let* ((valid-tools (cl-remove-if-not #'macher-agent-tool-valid-p allowed-tools))
         (tool-by-lisp
          (when (and valid-tools
                     (<= (length valid-tools)
                         macher-agent-sandbox--inline-signature-max-tools))
            (let ((ht (make-hash-table :test 'equal)))
              (dolist (tl valid-tools ht)
                (puthash (replace-regexp-in-string "_" "-" (gptel-tool-name tl)) tl ht)))))
         (lisp-names
          (when tool-names
            (sort
             (delete-dups
              (delq nil
                    (mapcar (lambda (nm)
                              (let ((s (cond ((stringp nm) nm)
                                             ((symbolp nm) (symbol-name nm))
                                             (t nil))))
                                (when (and s (not (string-empty-p s)))
                                  (replace-regexp-in-string "_" "-" s))))
                            tool-names)))
             #'string<)))
         (tools-line
          (if lisp-names
              (format "CURRENTLY ENABLED PTC FUNCTIONS (updated dynamically for THIS turn — supersedes any earlier `list-ptc-tools` output in conversation history): %s\n"
                      (mapconcat
                       (lambda (fn)
                         (if-let* ((tl (and tool-by-lisp (gethash fn tool-by-lisp))))
                             (format "`%s` %s" fn (macher-agent-sandbox--format-compact-arglist tl))
                           (format "`%s`" fn)))
                       lisp-names ", "))
            ""))
         (vfs-hint
          (if (or (member "insert-file-contents" lisp-names)
                  (member "write-region" lisp-names))
              "VFS file shims: read with `(with-temp-buffer (insert-file-contents PATH) (buffer-string))`; write with `(write-region CONTENT nil PATH)`.\n"
            "")))
    (concat
     "=== PTC-ONLY EXECUTION MODE ===\n"
     "Only `ptc_execution` is exposed as a tool. Every enabled tool (including any "
     "tool referenced in instructions or directives) is callable exclusively as an "
     "Emacs Lisp function inside `ptc_execution`.\n\n"
     (if bypass
         "Sandbox bypass is active for this buffer: `ptc_execution` evaluates directly in the live Emacs session with full host Emacs Lisp access (open buffers, buffer-local variables, files, processes, and active runtime state). Write Emacs Lisp directly without wrapping it in `eval-elisp-full`.\n\n"
       "")
     tools-line
     vfs-hint
     "Tool functions take positional arguments in schema order (never `:keyword` arguments); call `(describe-ptc-tool \"fn\")` before calling unfamiliar tools.\n"
     "Full parameter schemas are omitted from this prompt. Use `ptc_execution` to inspect them:\n"
     "- `(list-ptc-tools)` returns a formatted string listing all enabled tool function names and short descriptions (not a Lisp list; do not pass it to `member`).\n"
     "The list of tools can change between turns.\n"
     "- `(describe-ptc-tool \"function-name\")` or `(describe-ptc-tool '(\"fn1\" \"fn2\"))` "
     "returns exact parameter signatures, types, and calling rules as a formatted string.\n\n"
     "Write valid Emacs Lisp inside `ptc_execution`. Use `let*` to sequence calls, "
     "pass vectors `(vector ...)` for array parameters, and construct object plists with "
     "`(list :key \"value\")` or `'(:key \"value\")` (never unquoted `(:key \"value\")`). "
     "Return the result value directly (use `(list ...)` to return multiple values — never use "
     "`(print ...)` or `(message ...)` and do not wrap multiple reads/describes in `(progn ...)`, "
     "because only the script's final return value is sent back to you). "
     "Do not call `ptc_execution` with an empty or `nil` script; reply in plain text when no tool action is needed.")))

;;; PTC Execution Handlers

(defun macher-agent-sandbox--spoof-tool-ui (target-buf tool-name)
  "Simulate tool UI execution for TOOL-NAME symbol in TARGET-BUF."
  (cl-check-type target-buf buffer)
  (cl-check-type tool-name symbol)
  (let ((name-str (replace-regexp-in-string "_" "-" (symbol-name tool-name))))
    (macher-agent-notify-tool-status target-buf (format "PTC: %s" name-str))))

(defun macher-agent-sandbox--display-ptc-tool-execution (target-buf tool-name args &optional context)
  "Update tool execution UI on live TARGET-BUF for TOOL-NAME.
Runs pre-tool hooks with ARGS and optional CONTEXT."
  (cl-check-type target-buf buffer)
  (let* ((target-lisp-name (if (symbolp tool-name) (symbol-name tool-name) (format "%s" tool-name)))
         (original-name-str (replace-regexp-in-string "-" "_" target-lisp-name))
         (hyphen-name (replace-regexp-in-string "_" "-" target-lisp-name))
         (ctx (or (and (macher-agent-valid-context-p context) context)
                  (macher-agent-resolve-context target-buf)))
         (tool-var (intern-soft (format "macher-agent-%s-tool" hyphen-name)))
         (active-ptc-tools (bound-and-true-p macher-agent-sandbox-active-ptc-tools))
         (allow-list-tool (when active-ptc-tools
                            (cl-find-if
                             (lambda (tl)
                               (and (macher-agent-tool-valid-p tl)
                                    (member (gptel-tool-name tl)
                                            (list original-name-str hyphen-name target-lisp-name))))
                             active-ptc-tools)))
         (strict-ptc-only (and (macher-agent-sandbox-ptc-only-p) active-ptc-tools))
         (resolved-tool (or allow-list-tool
                            (unless strict-ptc-only
                              (or (let ((r1 (macher-agent-resolve-tool original-name-str nil nil ctx)))
                                    (when (macher-agent-tool-valid-p r1) r1))
                                  (let ((r2 (macher-agent-resolve-tool hyphen-name nil nil ctx)))
                                    (when (macher-agent-tool-valid-p r2) r2))
                                  (when (buffer-live-p target-buf)
                                    (cl-find-if
                                     (lambda (tl)
                                       (and (macher-agent-tool-valid-p tl)
                                            (member (gptel-tool-name tl)
                                                    (list original-name-str hyphen-name target-lisp-name))))
                                     (buffer-local-value 'gptel-tools target-buf)))
                                  (when (and tool-var (boundp tool-var)
                                             (macher-agent-tool-valid-p (symbol-value tool-var)))
                                    (symbol-value tool-var))))))
         (block-reason nil))
    (when (bound-and-true-p gptel-pre-tool-call-functions)
      (let ((macher-agent-extra-authorised-tools active-ptc-tools)
            (hook-tool-name (if (macher-agent-tool-valid-p resolved-tool)
                                (gptel-tool-name resolved-tool)
                              original-name-str)))
        (run-hook-wrapped
         'gptel-pre-tool-call-functions
         (lambda (f)
           (let ((res (ignore-errors
                        (funcall f (list :name hook-tool-name :args args
                                         :buffer (buffer-name target-buf)
                                         :model (bound-and-true-p gptel-model))))))
             (when (and res (listp res) (plist-get res :block))
               (setq block-reason (plist-get res :block))
               t))))))
    (if block-reason
        (error "%s" block-reason)
      (message "PTC Executing: %s" original-name-str)
      (macher-agent-sandbox--spoof-tool-ui target-buf (intern hyphen-name))
      (cons original-name-str resolved-tool))))

(defun macher-agent-sandbox--format-ptc-result-block (truncated-call call-str str-res)
  "Format PTC result block for display in buffer.
Includes TRUNCATED-CALL header, CALL-STR, and STR-RES output."
  (if (derived-mode-p 'org-mode)
      (format "\n#+begin_tool %s\n%s\n\n%s\n#+end_tool\n"
              truncated-call call-str str-res)
    (format "\n``` tool %s\n%s\n\n%s\n```\n"
            truncated-call call-str str-res)))

(defun macher-agent-sandbox--cycle-ptc-result-block ()
  "Cycle visibility of the PTC result block at point."
  (ignore-errors
    (if (derived-mode-p 'org-mode)
        (org-cycle)
      (when (fboundp 'gptel-markdown-cycle-block)
        (gptel-markdown-cycle-block)))))

(defun macher-agent-sandbox--insert-ptc-tool-result (target-buf call-str res-data original-name-str &optional resolved-tool)
  "Insert RES-DATA for CALL-STR and ORIGINAL-NAME-STR into TARGET-BUF.
Respects buffer-local `gptel-include-tool-results' and optional
RESOLVED-TOOL `:include' policy."
  (cl-check-type res-data string)
  (when (bound-and-true-p gptel-post-tool-call-functions)
    (run-hook-wrapped
     'gptel-post-tool-call-functions
     (lambda (f)
       (ignore-errors
         (funcall f (list :name original-name-str :call call-str :result res-data
                          :buffer (buffer-name target-buf) :model (bound-and-true-p gptel-model)))))))
  (when (and (bufferp target-buf)
             (buffer-live-p target-buf))
    (let* ((inc-mode (with-current-buffer target-buf
                       (bound-and-true-p gptel-include-tool-results)))
           (tool-inc (if (and resolved-tool (macher-agent-tool-valid-p resolved-tool))
                         (gptel-tool-include resolved-tool)
                       t))
           (eff-inc (if (eq inc-mode 'auto) tool-inc inc-mode)))
      (when eff-inc
        (with-current-buffer target-buf
          (save-excursion
            (let* ((inhibit-read-only t)
                   (fsm (or (bound-and-true-p macher-agent-active-fsm)
                            (macher-agent-get-active-fsm)))
                   (info (and fsm (fboundp 'gptel-fsm-info)
                              (ignore-errors (gptel-fsm-info fsm))))
                   (pos-m (and (listp info) (plist-get info :position)))
                   (track-m (and (listp info) (plist-get info :tracking-marker)))
                   (owns-fsm (and (listp info)
                                  (or (eq (plist-get info :buffer) target-buf)
                                      (and (markerp pos-m) (eq (marker-buffer pos-m) target-buf))
                                      (and (markerp track-m) (eq (marker-buffer track-m) target-buf))))))
              (cond
               ((and owns-fsm (markerp track-m) (eq (marker-buffer track-m) target-buf))
                (set-marker-insertion-type track-m t)
                (goto-char track-m))
               ((and owns-fsm (markerp pos-m) (eq (marker-buffer pos-m) target-buf))
                (goto-char pos-m)
                (setq track-m (set-marker (make-marker) (point) target-buf))
                (set-marker-insertion-type track-m t)
                (setq info (plist-put info :tracking-marker track-m))
                (macher-agent-set-fsm-info fsm info))
               (t
                (goto-char (point-max))))
              (let ((truncated-call (truncate-string-to-width call-str 60 nil nil " ...)"))
                    (display-res (if (eq eff-inc 'call)
                                     "(Cached tool result — available during original generation)"
                                   res-data))
                    (start-pt (point)))
                (insert (macher-agent-sandbox--format-ptc-result-block truncated-call call-str display-res))
                (add-text-properties start-pt (point) '(gptel ignore macher-agent-ptc-log t))
                (when (and owns-fsm (markerp track-m) (eq (marker-buffer track-m) target-buf))
                  (let ((tool-m (plist-get info :tool-marker)))
                    (if (and (markerp tool-m) (eq (marker-buffer tool-m) target-buf))
                        (move-marker tool-m track-m)
                      (setq info (plist-put info :tool-marker (copy-marker track-m nil)))
                      (macher-agent-set-fsm-info fsm info))))
                (goto-char start-pt)
                (forward-line 1)
                (macher-agent-sandbox--cycle-ptc-result-block)))))))))

(defun macher-agent-sandbox--coerce-arg-for-spec (val arg-spec)
  "Coerce VAL to a vector when ARG-SPEC declares `:type \"array\"'."
  (let ((arg-type (plist-get arg-spec :type)))
    (if (and (member arg-type '(array "array"))
             (listp val)
             (not (null val)))
        (vconcat val)
      val)))

(defun macher-agent-sandbox--resolve-positional-args (resolved-tool user-args)
  "Convert USER-ARGS into positional arguments using RESOLVED-TOOL `:args'."
  (let* ((arg-specs (gptel-tool-args resolved-tool))
         (tool-name (gptel-tool-name resolved-tool)))
    (if (and (consp user-args) (keywordp (car user-args)))
        (progn
          (when (cl-oddp (length user-args))
            (error "Odd number of keyword arguments for tool '%s'" tool-name))
          (let* ((valid-kws nil)
                 (expected-names nil))
            (dolist (arg-spec arg-specs)
              (let* ((raw-name (plist-get arg-spec :name))
                     (name-str (if (symbolp raw-name) (symbol-name raw-name) raw-name))
                     (under-kw (intern (concat ":" (replace-regexp-in-string "-" "_" name-str))))
                     (hyphen-kw (intern (concat ":" (replace-regexp-in-string "_" "-" name-str)))))
                (push under-kw valid-kws)
                (push hyphen-kw valid-kws)
                (push name-str expected-names)))
            (setq expected-names (nreverse expected-names))
            (let ((cursor user-args))
              (while cursor
                (let ((kw (car cursor)))
                  (unless (keywordp kw)
                    (error "Expected keyword argument for tool '%s', got %S" tool-name kw))
                  (unless (memq kw valid-kws)
                    (error "Unknown keyword argument %s for tool '%s'; expected parameters: %s"
                           kw tool-name
                           (if expected-names (string-join expected-names ", ") "none"))))
                (setq cursor (cddr cursor))))
            (let ((mapped
                   (mapcar (lambda (arg-spec)
                             (let* ((raw-name (plist-get arg-spec :name))
                                    (name-str (if (symbolp raw-name) (symbol-name raw-name) raw-name))
                                    (under-kw (intern (concat ":" (replace-regexp-in-string "-" "_" name-str))))
                                    (hyphen-kw (intern (concat ":" (replace-regexp-in-string "_" "-" name-str))))
                                    (has-under (plist-member user-args under-kw))
                                    (has-hyphen (plist-member user-args hyphen-kw))
                                    (raw-val (cond (has-under (plist-get user-args under-kw))
                                                   (has-hyphen (plist-get user-args hyphen-kw))
                                                   (t nil))))
                               (when (and (not (plist-get arg-spec :optional))
                                          (not (or has-under has-hyphen)))
                                 (error "Missing required parameter '%s' for tool '%s'"
                                        name-str tool-name))
                               (macher-agent-sandbox--coerce-arg-for-spec raw-val arg-spec)))
                           arg-specs)))
              (reverse (seq-drop-while #'null (reverse mapped))))))
      (cl-loop for val in user-args
               for tail on arg-specs
               collect (macher-agent-sandbox--coerce-arg-for-spec val (car tail)) into coerced
               finally return (append coerced (nthcdr (length coerced) user-args))))))

(defun macher-agent-sandbox--ptc-fn-expects-callback-p (ptc-fn)
  "Return non-nil when PTC-FN declares a `callback' parameter."
  (let ((arglist (ignore-errors (help-function-arglist ptc-fn t))))
    (and (listp arglist)
         (memq 'callback arglist)
         t)))

(defun macher-agent-sandbox--pad-call-args (fn call-args)
  "Pad CALL-ARGS with trailing nil values when FN requires more positional args."
  (let* ((arity (ignore-errors (func-arity fn)))
         (min-arity (and (consp arity) (integerp (car arity)) (car arity))))
    (if (and min-arity (< (length call-args) min-arity))
        (append call-args (make-list (- min-arity (length call-args)) nil))
      call-args)))

(defun macher-agent-sandbox--dispatch-ptc-primitive (context target-buf tool-lisp-sym resolved-tool user-args ptc-callback &optional on-error stop-iter-fn)
  "Dispatch PTC primitive TOOL-LISP-SYM in CONTEXT and TARGET-BUF.
Calls RESOLVED-TOOL with USER-ARGS via `ptc-function' or `gptel-tool',
passing the result to PTC-CALLBACK, or reporting errors via ON-ERROR and
STOP-ITER-FN."
  (cl-check-type context macher-agent-context)
  (cl-check-type target-buf buffer)
  (cl-check-type tool-lisp-sym symbol)
  (cl-check-type resolved-tool gptel-tool)
  (let* ((clean-name (gptel-tool-name resolved-tool))
         (hyphen-name (replace-regexp-in-string "_" "-" clean-name))
         (under-name (replace-regexp-in-string "-" "_" clean-name))
         (tool-var-hyphen (intern-soft (format "macher-agent-%s-tool" hyphen-name)))
         (tool-var-under (intern-soft (format "macher-agent-%s-tool" under-name)))
         (ws-override-entry (and (hash-table-p macher-agent-sandbox-workspace-tool-overrides)
                                 (gethash resolved-tool macher-agent-sandbox-workspace-tool-overrides)))
         (ptc-fn (if ws-override-entry
                     (when (functionp ws-override-entry) ws-override-entry)
                   (or (get tool-lisp-sym 'ptc-function)
                       (get tool-lisp-sym 'command-fn)
                       (when tool-var-hyphen (get tool-var-hyphen 'ptc-function))
                       (when tool-var-under (get tool-var-under 'ptc-function))
                       (get (intern-soft clean-name) 'ptc-function)
                       (when (intern-soft hyphen-name) (get (intern-soft hyphen-name) 'ptc-function))
                       (when (intern-soft under-name) (get (intern-soft under-name) 'ptc-function)))))
         (prefer-tool-fn (and ptc-fn
                              (gptel-tool-async resolved-tool)
                              (functionp (gptel-tool-function resolved-tool))
                              (macher-agent-sandbox--ptc-fn-expects-callback-p ptc-fn)))
         (pos-args-err nil)
         (pos-args (condition-case err
                       (macher-agent-sandbox--resolve-positional-args resolved-tool user-args)
                     (error
                      (setq pos-args-err (error-message-string err))
                      nil)))
         (run-in-target
          (lambda (fn)
            (if (buffer-live-p target-buf)
                (with-current-buffer target-buf
                  (setq-local macher-agent-persistent-context context)
                  (funcall fn))
              (if stop-iter-fn
                  (funcall stop-iter-fn "Target buffer was closed before PTC tool dispatch")
                (when (functionp on-error)
                  (funcall on-error (list :status 'error
                                          :error "Target buffer was closed before PTC tool dispatch"))))))))
    (macher-agent-log-tool-intent context "ptc" clean-name user-args)
    (cond
     (pos-args-err
      (if stop-iter-fn
          (funcall stop-iter-fn pos-args-err)
        (when (functionp on-error)
          (funcall on-error (list :status 'error :error pos-args-err)))))
     ((and ptc-fn (not prefer-tool-fn))
      (funcall run-in-target
               (lambda ()
                 (condition-case cmd-err
                     (let ((res (apply ptc-fn pos-args)))
                       (if (functionp res)
                           (funcall res ptc-callback)
                         (funcall ptc-callback res)))
                   (error
                    (if stop-iter-fn
                        (funcall stop-iter-fn (error-message-string cmd-err))
                      (when (functionp on-error)
                        (funcall on-error (list :status 'error :error (error-message-string cmd-err))))))))))
     ((gptel-tool-function resolved-tool)
      (funcall run-in-target
               (lambda ()
                 (condition-case tool-err
                     (let* ((fn (gptel-tool-function resolved-tool))
                            (is-async (gptel-tool-async resolved-tool))
                            (raw-call-args
                             (if is-async
                                 (cons (lambda (res &optional err)
                                         (if err
                                             (if stop-iter-fn
                                                 (funcall stop-iter-fn err)
                                               (when (functionp on-error) (funcall on-error err)))
                                           (funcall ptc-callback res)))
                                       pos-args)
                               pos-args))
                            (call-args (macher-agent-sandbox--pad-call-args fn raw-call-args)))
                       (if is-async
                           (apply fn call-args)
                         (funcall ptc-callback (apply fn call-args))))
                   (wrong-number-of-arguments
                    (condition-case retry-err
                        (let* ((fn (gptel-tool-function resolved-tool))
                               (fn-arglist (ignore-errors (help-function-arglist fn t)))
                               (expects-ctx (and (listp fn-arglist)
                                                 (memq (car fn-arglist) '(context ctx _context _ctx))))
                               (call-args (cons (lambda (res &optional err)
                                                  (if err
                                                      (if stop-iter-fn
                                                          (funcall stop-iter-fn err)
                                                        (when (functionp on-error) (funcall on-error err)))
                                                    (funcall ptc-callback res)))
                                                pos-args)))
                          (if expects-ctx
                              (apply fn context call-args)
                            (signal 'wrong-number-of-arguments (list clean-name (length pos-args)))))
                      (error
                       (let ((msg (format "Invalid arguments for tool '%s': %s"
                                          clean-name (error-message-string retry-err))))
                         (if stop-iter-fn
                             (funcall stop-iter-fn msg)
                           (when (functionp on-error)
                             (funcall on-error (list :status 'error :error msg))))))))
                   (error
                    (if stop-iter-fn
                        (funcall stop-iter-fn (error-message-string tool-err))
                      (when (functionp on-error)
                        (funcall on-error (list :status 'error :error (error-message-string tool-err))))))))))
     (t
      (let ((msg (format "ERROR: Tool '%s' is not accessible in this context or is no longer available. Please select another tool or approach." clean-name)))
        (if stop-iter-fn
            (funcall stop-iter-fn msg)
          (when (functionp on-error)
            (funcall on-error (list :status 'error :error msg)))))))))



(defun macher-agent-sandbox--schedule-resume (exec-state &rest args)
  "Schedule PTC resume step with ARGS and store timer in EXEC-STATE."
  (unless (and (listp exec-state) (plist-get exec-state :finished))
    (let ((timer (apply #'run-at-time 0 nil #'macher-agent-sandbox--ptc-resume-step args)))
      (when (listp exec-state)
        (plist-put exec-state :timer timer))
      timer)))

(defun macher-agent-sandbox--abort-child-subagents (context parent-buf)
  "Abort active child subagents under CONTEXT, excluding PARENT-BUF."
  (when (and (macher-agent-context-p context)
             (fboundp 'macher-agent-bridge-abort))
    (dolist (entry (macher-agent-context-subagents context))
      (let* ((name (if (consp entry) (car entry) entry))
             (sub-buf (when (stringp name) (get-buffer name))))
        (when (and (buffer-live-p sub-buf)
                   (not (eq sub-buf parent-buf)))
          (ignore-errors (macher-agent-bridge-abort sub-buf)))))))

(defun macher-agent-sandbox--ptc-handle-yielded-value (yielded-val context target-buf ptc-callback &optional on-error stop-iter-fn exec-state)
  "Dispatch YIELDED-VAL tool call in CONTEXT and TARGET-BUF.
Resumes via PTC-CALLBACK or reports failures to ON-ERROR and
STOP-ITER-FN, skipping stale writes when EXEC-STATE is finished."
  (cl-check-type context macher-agent-context)
  (cl-check-type target-buf buffer)
  (if (or (macher-agent-tool-call-p yielded-val) (listp yielded-val))
      (let* ((tool-lisp-sym (if (macher-agent-tool-call-p yielded-val)
                                (macher-agent-tool-call-name yielded-val)
                              (car yielded-val)))
             (args (if (macher-agent-tool-call-p yielded-val)
                       (macher-agent-tool-call-args yielded-val)
                     (cdr yielded-val)))
             (tool-info (macher-agent-sandbox--display-ptc-tool-execution target-buf tool-lisp-sym args context))
             (original-name-str (car tool-info))
             (resolved-tool (cdr tool-info))
             (call-str (prin1-to-string `(:name ,original-name-str :args ,args)))
             (cb (lambda (res-data)
                   (unless (and (listp exec-state) (plist-get exec-state :finished))
                     (let ((str-res (if (stringp res-data) res-data (prin1-to-string res-data))))
                       (macher-agent-sandbox--insert-ptc-tool-result
                        target-buf call-str str-res original-name-str resolved-tool)
                       (funcall ptc-callback res-data))))))
        (if (and resolved-tool (macher-agent-tool-valid-p resolved-tool))
            (macher-agent-sandbox--dispatch-ptc-primitive
             context target-buf tool-lisp-sym resolved-tool args
             cb on-error stop-iter-fn)
          (let ((reason (format "ERROR: Tool '%s' is not accessible in this context or is no longer available." original-name-str)))
            (if stop-iter-fn
                (funcall stop-iter-fn reason)
              (if (functionp on-error)
                  (funcall on-error (list :status 'error :error reason))
                (funcall cb (list :status 'error :error reason)))))))
    (let ((reason (format "Unexpected yield from PTC sandbox: %S" yielded-val)))
      (if stop-iter-fn
          (funcall stop-iter-fn reason)
        (when (functionp on-error)
          (funcall on-error (list :status 'error :error reason)))))))

(defun macher-agent-sandbox--close-iterator (exec-state)
  "Close any active generator iterator tracked on EXEC-STATE."
  (when (listp exec-state)
    (when-let* ((it (plist-get exec-state :iterator)))
      (plist-put exec-state :iterator nil)
      (let ((macher-agent-sandbox--bypass-active (plist-get exec-state :bypass-p))
            (macher-agent-sandbox--exec-state exec-state)
            (macher-agent-sandbox--globals (plist-get exec-state :globals))
            (macher-agent-sandbox--primitives (plist-get exec-state :primitives))
            (macher-agent-sandbox--functions (plist-get exec-state :functions)))
        (ignore-errors (iter-close it))))))

(defun macher-agent-sandbox--ptc-resume-step (iterator resolved-ctx resolved-buf active-ptc-prims on-success on-error stop-iter-fn input &optional active-ptc-tools temp-buf-state exec-state)
  "Advance PTC ITERATOR iteratively via a trampoline starting with INPUT.
Runs inside RESOLVED-BUF with RESOLVED-CTX, ACTIVE-PTC-PRIMS, optional
ACTIVE-PTC-TOOLS, TEMP-BUF-STATE, and EXEC-STATE, routing outcomes to
ON-SUCCESS, ON-ERROR, and STOP-ITER-FN without blocking the event loop."
  (unless (and (listp exec-state) (plist-get exec-state :finished))
    (when (listp exec-state)
      (plist-put exec-state :timer nil))
    (if (not (buffer-live-p resolved-buf))
        (progn
          (when (listp exec-state) (plist-put exec-state :finished t))
          (macher-agent-sandbox--close-iterator exec-state)
          (macher-agent-sandbox--cleanup-temp-buffers temp-buf-state)
          (when-let* ((ps (and (listp exec-state) (plist-get exec-state :cancel-scope))))
            (macher-agent-cancel-scope-abort ps))
          (when (functionp on-error)
            (funcall on-error (list :status 'error :error "Target buffer was killed during PTC execution"))))
      (let* ((yield-p (if (and (listp exec-state) (plist-member exec-state :yield-p))
                          (plist-get exec-state :yield-p)
                        (macher-agent-sandbox--should-yield-p)))
             (slice-start (float-time))
             (max-cpu (when (and (numberp macher-agent-sandbox-max-cpu-seconds)
                                 (> macher-agent-sandbox-max-cpu-seconds 0))
                        (float macher-agent-sandbox-max-cpu-seconds)))
             (cpu-used (or (and (listp exec-state) (plist-get exec-state :cpu-elapsed)) 0.0))
             (macher-agent-sandbox--slice-start-time slice-start)
             (macher-agent-sandbox--cpu-budget-remaining
              (when max-cpu (max 0.0 (- max-cpu cpu-used))))
             (macher-agent-sandbox--slice-deadline
              (when yield-p
                (+ slice-start
                   (max 0.001 (float (or macher-agent-sandbox-time-slice-seconds 0.015))))))
             (bypass-p (and (listp exec-state) (plist-get exec-state :bypass-p)))
             (ptc-scope (and (listp exec-state) (plist-get exec-state :cancel-scope)))
             (macher-agent-active-cancel-scope (or ptc-scope macher-agent-active-cancel-scope))
             (macher-agent-sandbox-active-ptc-execution t)
             (macher-agent-sandbox-active-ptc-primitives active-ptc-prims)
             (macher-agent-sandbox-active-ptc-tools active-ptc-tools)
             (macher-agent-sandbox--bypass-active bypass-p)
             (macher-agent-sandbox--exec-state exec-state)
             (macher-agent-sandbox--temp-buffer-state temp-buf-state)
             (macher-agent-sandbox--globals
              (or (and (listp exec-state) (plist-get exec-state :globals))
                  macher-agent-sandbox--globals))
             (macher-agent-sandbox--primitives
              (or (and (listp exec-state) (plist-get exec-state :primitives))
                  macher-agent-sandbox--primitives))
             (macher-agent-sandbox--functions
              (or (and (listp exec-state) (plist-get exec-state :functions))
                  macher-agent-sandbox--functions))
             (cur-input input)
             (running t))
        (unwind-protect
            (while running
              (setq running nil)
              (condition-case iter-err
                  (let* ((step-buf (or (and bypass-p
                                            (plist-get exec-state :eval-buf)
                                            (buffer-live-p (plist-get exec-state :eval-buf))
                                            (plist-get exec-state :eval-buf))
                                       resolved-buf))
                         (step (if (and (bufferp step-buf) (buffer-live-p step-buf))
                                   (with-current-buffer step-buf
                                     (prog1 (iter-next iterator cur-input)
                                       (when bypass-p
                                         (plist-put exec-state :eval-buf (current-buffer)))))
                                 (error "Target buffer was closed during PTC execution"))))
                    (cond
                     ((eq step macher-agent-sandbox--yield-marker)
                      (macher-agent-sandbox--schedule-resume
                       exec-state
                       iterator resolved-ctx resolved-buf active-ptc-prims
                       on-success on-error stop-iter-fn nil
                       active-ptc-tools temp-buf-state exec-state))
                     ((not (macher-agent-tool-call-p step))
                      (setq cur-input step
                            running t))
                     (t
                      (let ((in-dispatch t)
                            (sync-resolved nil)
                            (sync-val nil)
                            (resumed nil))
                        (let ((resume-cb
                               (lambda (next-input)
                                 (unless (or resumed
                                             (and (listp exec-state)
                                                  (plist-get exec-state :finished)))
                                   (setq resumed t)
                                   (if in-dispatch
                                       (setq sync-resolved t
                                             sync-val next-input)
                                     (if yield-p
                                         (macher-agent-sandbox--schedule-resume
                                          exec-state
                                          iterator resolved-ctx resolved-buf active-ptc-prims
                                          on-success on-error stop-iter-fn next-input
                                          active-ptc-tools temp-buf-state exec-state)
                                       (macher-agent-sandbox--ptc-resume-step
                                        iterator resolved-ctx resolved-buf active-ptc-prims
                                        on-success on-error stop-iter-fn next-input
                                        active-ptc-tools temp-buf-state exec-state)))))))
                          (macher-agent-sandbox--ptc-handle-yielded-value
                           step resolved-ctx resolved-buf resume-cb on-error stop-iter-fn exec-state)
                          (setq in-dispatch nil)
                          (when (and sync-resolved
                                     (not (and (listp exec-state)
                                               (plist-get exec-state :finished))))
                            (if (and yield-p (macher-agent-sandbox--check-budget-and-yield-p))
                                (macher-agent-sandbox--schedule-resume
                                 exec-state
                                 iterator resolved-ctx resolved-buf active-ptc-prims
                                 on-success on-error stop-iter-fn sync-val
                                 active-ptc-tools temp-buf-state exec-state)
                              (setq cur-input sync-val
                                    running t))))))))
                (iter-end-of-sequence
                 (unless (and (listp exec-state) (plist-get exec-state :finished))
                   (when (listp exec-state)
                     (plist-put exec-state :finished t)
                     (plist-put exec-state :iterator nil))
                   (macher-agent-sandbox--cleanup-temp-buffers temp-buf-state)
                   (when ptc-scope
                     (macher-agent-cancel-scope-unregister
                      ptc-scope (plist-get exec-state :cancel-fn))
                     (macher-agent-cancel-scope-detach ptc-scope))
                   (when (functionp on-success)
                     (let ((print-circle t))
                       (condition-case cb-err
                           (if (buffer-live-p resolved-buf)
                               (with-current-buffer resolved-buf
                                 (funcall on-success (cdr iter-err)))
                             (funcall on-success (cdr iter-err)))
                         (error
                          (when (functionp on-error)
                            (funcall on-error
                                     (list :status 'error
                                           :error (error-message-string cb-err))))))))))
                (macher-agent-sandbox-fatal
                 (unless (and (listp exec-state) (plist-get exec-state :finished))
                   (when (listp exec-state) (plist-put exec-state :finished t))
                   (macher-agent-sandbox--close-iterator exec-state)
                   (macher-agent-sandbox--cleanup-temp-buffers temp-buf-state)
                   (when ptc-scope
                     (macher-agent-cancel-scope-abort ptc-scope))
                   (let ((msg (or (cadr iter-err) (error-message-string iter-err))))
                     (when (functionp on-error)
                       (let ((print-circle t))
                         (ignore-errors
                           (if (buffer-live-p resolved-buf)
                               (with-current-buffer resolved-buf
                                 (funcall on-error (list :status 'error :error msg)))
                             (funcall on-error (list :status 'error :error msg)))))))))
                (error
                 (unless (and (listp exec-state) (plist-get exec-state :finished))
                   (when (listp exec-state) (plist-put exec-state :finished t))
                   (macher-agent-sandbox--close-iterator exec-state)
                   (macher-agent-sandbox--cleanup-temp-buffers temp-buf-state)
                   (when ptc-scope
                     (macher-agent-cancel-scope-abort ptc-scope))
                   (when (functionp on-error)
                     (let ((print-circle t))
                       (ignore-errors
                         (if (buffer-live-p resolved-buf)
                             (with-current-buffer resolved-buf
                               (funcall on-error (list :status 'error :error (error-message-string iter-err))))
                           (funcall on-error (list :status 'error :error (error-message-string iter-err)))))))))))
          (when (listp exec-state)
            (plist-put exec-state :cpu-elapsed
                       (+ (or (plist-get exec-state :cpu-elapsed) 0.0)
                          (- (float-time) slice-start)))))))))

(defun macher-agent-sandbox--ptc-resume-loop-start (iterator resolved-ctx resolved-buf active-ptc-prims on-success on-error stop-iter-fn &optional active-ptc-tools temp-buf-state exec-state)
  "Start PTC execution loop for ITERATOR with ACTIVE-PTC-PRIMS.
Evaluates inside RESOLVED-BUF with RESOLVED-CTX, optional
ACTIVE-PTC-TOOLS, TEMP-BUF-STATE, and EXEC-STATE, routing outcomes to
ON-SUCCESS, ON-ERROR, and STOP-ITER-FN."
  (let ((yield-p (if (and (listp exec-state) (plist-member exec-state :yield-p))
                     (plist-get exec-state :yield-p)
                   (macher-agent-sandbox--should-yield-p))))
    (if yield-p
        (macher-agent-sandbox--schedule-resume
         exec-state
         iterator resolved-ctx resolved-buf active-ptc-prims
         on-success on-error stop-iter-fn nil active-ptc-tools temp-buf-state exec-state)
      (macher-agent-sandbox--ptc-resume-step
       iterator resolved-ctx resolved-buf active-ptc-prims
       on-success on-error stop-iter-fn nil active-ptc-tools temp-buf-state exec-state))))

(defun macher-agent-sandbox-execute-ptc-script (script context target-buf on-success on-error &optional extra-operations ptc-tools)
  "Execute PTC SCRIPT using CONTEXT in TARGET-BUF.
Invokes ON-SUCCESS or ON-ERROR, optionally allowing EXTRA-OPERATIONS and
explicit PTC-TOOLS structs.  Returns a zero-argument cancellation
function that aborts in-flight execution, cancels pending yield timers,
cleans up temporary buffers, and aborts child subagents."
  (cl-check-type script string)
  (cl-check-type target-buf (or buffer string null))
  (cl-check-type on-success (or function null))
  (cl-check-type on-error (or function null))
  (cl-check-type extra-operations (or hash-table list null))
  (let* ((caller-buf (current-buffer))
         (caller-prims (bound-and-true-p macher-agent-sandbox-active-ptc-primitives))
         (resolved-buf (cond
                        ((bufferp target-buf) target-buf)
                        ((stringp target-buf) (get-buffer-create target-buf))
                        (t caller-buf)))
         (resolved-ctx (or (macher-agent-resolve-context context)
                           (macher-agent-resolve-context resolved-buf)
                           (macher-agent-make-context
                            :id "ptc-ctx"
                            :project-root (macher-agent-root default-directory)
                            :origin-buffer resolved-buf
                            :tools (make-hash-table :test 'equal))))
         (ctx-sb (macher-agent-sandbox-get-state
                  resolved-ctx
                  (when (buffer-live-p resolved-buf)
                    (buffer-name resolved-buf))))
         (ctx-prims (when (listp ctx-sb) (plist-get ctx-sb :ptc-primitives)))
         (ctx-tools (when (listp ctx-sb) (plist-get ctx-sb :ptc-tools)))
         (buf-prims (with-current-buffer resolved-buf
                      (bound-and-true-p macher-agent-sandbox-active-ptc-primitives)))
         (buf-tools (with-current-buffer resolved-buf
                      (bound-and-true-p macher-agent-sandbox-active-ptc-tools)))
         (active-ptc-tools (or ptc-tools ctx-tools buf-tools))
         (prims (append
                 '(nreverse sort delete delq nconc plist-put aset puthash remhash error signal message random emacs-version)
                 extra-operations))
         (active-ptc-prims
          (if (and (macher-agent-sandbox-ptc-only-p)
                   (or extra-operations active-ptc-tools))
              (delete-dups
               (or extra-operations
                   (delq nil (mapcar #'macher-agent-canonical-tool-name active-ptc-tools))))
            (delete-dups (append extra-operations
                                 ctx-prims
                                 buf-prims
                                 (when (or (eq caller-buf resolved-buf)
                                           (and (null extra-operations)
                                                (null ctx-prims)
                                                (null buf-prims)))
                                   caller-prims)))))
         (yield-p (macher-agent-sandbox--should-yield-p))
         (bypass-p (and (buffer-live-p resolved-buf)
                        (buffer-local-value 'macher-agent-sandbox-bypass resolved-buf)))
         (unit-scope (macher-agent-cancel-scope-ensure resolved-buf))
         (ptc-scope (macher-agent-cancel-scope-make-child unit-scope))
         (exec-globals (make-hash-table :test 'eq))
         (exec-primitives nil)
         (exec-functions (make-hash-table :test 'eq))
         (exec-state (list :finished nil :aborted nil :timer nil :cpu-elapsed 0.0
                           :yield-p yield-p :bypass-p bypass-p
                           :has-sandbox-closures nil :eval-buf nil
                           :iterator nil
                           :cancel-scope ptc-scope
                           :cancel-fn nil
                           :ptc-primitives active-ptc-prims
                           :ptc-tools active-ptc-tools
                           :globals exec-globals
                           :primitives nil
                           :functions exec-functions))
         (temp-buf-state (list :stack nil :all nil))
         (cancel-fn
          (lambda ()
            (unless (plist-get exec-state :finished)
              (plist-put exec-state :finished t)
              (plist-put exec-state :aborted t)
              (when-let* ((tmr (plist-get exec-state :timer)))
                (plist-put exec-state :timer nil)
                (when (timerp tmr)
                  (cancel-timer tmr)))
              (macher-agent-sandbox--close-iterator exec-state)
              (macher-agent-sandbox--cleanup-temp-buffers temp-buf-state)
              (macher-agent-sandbox--abort-child-subagents resolved-ctx resolved-buf))
            (unless (macher-agent-cancel-scope-aborted-p ptc-scope)
              (macher-agent-cancel-scope-abort ptc-scope))))
         (safe-on-success
          (lambda (val)
            (when (functionp on-success)
              (funcall on-success val))))
         (safe-on-error
          (lambda (err-obj)
            (when (functionp on-error)
              (funcall on-error err-obj))))
         (macher-agent-active-cancel-scope ptc-scope)
         (macher-agent-sandbox-active-ptc-execution t)
         (macher-agent-sandbox-active-ptc-tools active-ptc-tools))
    (cl-check-type resolved-ctx macher-agent-context)
    (plist-put exec-state :cancel-fn cancel-fn)
    (macher-agent-cancel-scope-register ptc-scope cancel-fn)
    (condition-case err
        (let* ((ws-root (or (macher-agent-context-project-root resolved-ctx)
                            (with-current-buffer resolved-buf default-directory)))
               (macher-agent-sandbox--globals exec-globals)
               (macher-agent-sandbox--primitives nil)
               (macher-agent-sandbox--functions exec-functions))
          (with-current-buffer resolved-buf
            (setq-local macher-agent-persistent-context resolved-ctx)
            (unless bypass-p
              (when (stringp ws-root)
                (puthash 'default-directory
                         (file-name-as-directory ws-root)
                         exec-globals))
              (macher-agent-sandbox--init prims)
              (setq exec-primitives macher-agent-sandbox--primitives)
              (plist-put exec-state :primitives exec-primitives)))
          (let* ((raw-ast (read (format "(progn\n%s\n)" script)))
                 (has-ptc (and bypass-p
                               (let ((macher-agent-sandbox-active-ptc-primitives active-ptc-prims)
                                     (macher-agent-sandbox-active-ptc-tools active-ptc-tools))
                                 (with-current-buffer resolved-buf
                                   (macher-agent-sandbox--contains-ptc-call-p raw-ast))))))
            (if (and bypass-p (not has-ptc))
                (let ((run-native
                       (lambda ()
                         (unless (plist-get exec-state :finished)
                           (plist-put exec-state :timer nil)
                           (if (not (buffer-live-p resolved-buf))
                               (progn
                                 (plist-put exec-state :finished t)
                                 (macher-agent-cancel-scope-abort ptc-scope)
                                 (funcall safe-on-error
                                          (list :status 'error :error "Target buffer was killed during PTC execution")))
                             (condition-case eval-err
                                 (let* ((macher-agent-active-cancel-scope ptc-scope)
                                        (macher-agent-sandbox-active-ptc-execution t)
                                        (macher-agent-sandbox-active-ptc-primitives active-ptc-prims)
                                        (macher-agent-sandbox-active-ptc-tools active-ptc-tools)
                                        (macher-agent-sandbox--bypass-active t)
                                        (macher-agent-sandbox--exec-state exec-state)
                                        (val (with-current-buffer resolved-buf
                                               (macher-agent-sandbox--eval-native raw-ast nil))))
                                   (unless (plist-get exec-state :finished)
                                     (plist-put exec-state :finished t)
                                     (macher-agent-cancel-scope-unregister ptc-scope cancel-fn)
                                     (macher-agent-cancel-scope-detach ptc-scope)
                                     (if (buffer-live-p resolved-buf)
                                         (with-current-buffer resolved-buf
                                           (funcall safe-on-success val))
                                       (funcall safe-on-success val))))
                               (error
                                (unless (plist-get exec-state :finished)
                                  (plist-put exec-state :finished t)
                                  (macher-agent-cancel-scope-abort ptc-scope)
                                  (let ((payload (list :status 'error :error (error-message-string eval-err))))
                                    (if (buffer-live-p resolved-buf)
                                        (with-current-buffer resolved-buf
                                          (funcall safe-on-error payload))
                                      (funcall safe-on-error payload)))))))))))
                  (if yield-p
                      (plist-put exec-state :timer (run-at-time 0 nil run-native))
                    (funcall run-native))
                  cancel-fn)
              (let* ((ast (macroexpand-all raw-ast
                                           (unless bypass-p
                                             macher-agent-sandbox--macroexpand-env)))
                     (iterator (with-current-buffer resolved-buf
                                 (macher-agent-sandbox--eval-iter ast nil)))
                     (_ (plist-put exec-state :iterator iterator))
                     (stop-iter-fn
                      (lambda (reason)
                        (unless (plist-get exec-state :finished)
                          (plist-put exec-state :finished t)
                          (macher-agent-sandbox--close-iterator exec-state)
                          (macher-agent-sandbox--cleanup-temp-buffers temp-buf-state)
                          (macher-agent-cancel-scope-abort ptc-scope)
                          (let ((err-payload (if (and (listp reason) (plist-get reason :error))
                                                 reason
                                               (list :status 'error :error reason))))
                            (if (buffer-live-p resolved-buf)
                                (with-current-buffer resolved-buf
                                  (funcall safe-on-error err-payload))
                              (funcall safe-on-error err-payload)))))))
                (macher-agent-sandbox--ptc-resume-loop-start
                 iterator resolved-ctx resolved-buf active-ptc-prims
                 safe-on-success safe-on-error stop-iter-fn active-ptc-tools
                 temp-buf-state exec-state)
                cancel-fn))))
      (error
       (unless (plist-get exec-state :finished)
         (plist-put exec-state :finished t)
         (when-let* ((tmr (plist-get exec-state :timer)))
           (plist-put exec-state :timer nil)
           (when (timerp tmr)
             (cancel-timer tmr)))
         (macher-agent-sandbox--close-iterator exec-state)
         (macher-agent-sandbox--cleanup-temp-buffers temp-buf-state)
         (macher-agent-cancel-scope-abort ptc-scope)
         (funcall safe-on-error (list :status 'error :error (error-message-string err))))
       cancel-fn))))

(defun macher-agent-sandbox-run (expression extra-operations context target-buf)
  "Execute Lisp EXPRESSION in sandbox with EXTRA-OPERATIONS.
Evaluates inside TARGET-BUF using CONTEXT."
  (let* ((target-name (if (and (bufferp target-buf) (buffer-live-p target-buf))
                          (buffer-name target-buf)
                        (buffer-name (current-buffer))))
         (caller-prims (or (when (macher-agent-valid-context-p context)
                             (let ((sb (macher-agent-sandbox-get-state context target-name)))
                               (when (listp sb) (plist-get sb :ptc-primitives))))
                           (bound-and-true-p macher-agent-sandbox-active-ptc-primitives)))
         (run-eval
          (lambda ()
            (let* ((bypass-p (bound-and-true-p macher-agent-sandbox-bypass))
                   (macher-agent-sandbox-active-ptc-primitives
                    (or (bound-and-true-p macher-agent-sandbox-active-ptc-primitives)
                        caller-prims))
                   (macher-agent-sandbox--bypass-active bypass-p)
                   (macher-agent-sandbox--exec-state (list :bypass-p bypass-p :has-sandbox-closures nil))
                   (macher-agent-sandbox--primitives (make-hash-table :test 'eq))
                   (macher-agent-sandbox--functions (make-hash-table :test 'eq))
                   (macher-agent-sandbox--globals (make-hash-table :test 'eq)))
              (unless bypass-p
                (macher-agent-sandbox--init extra-operations))
              (let* ((macher-agent-sandbox--temp-buffer-state (list :stack nil :all nil))
                     (iterator (macher-agent-sandbox--eval-iter
                                (macroexpand-all expression
                                                 (unless bypass-p
                                                   macher-agent-sandbox--macroexpand-env))
                                nil))
                     (yield-val nil)
                     (next-yield nil))
                (condition-case err
                    (while t
                      (setq next-yield (iter-next iterator yield-val))
                      (let ((tc (cond
                                 ((macher-agent-tool-call-p next-yield) next-yield)
                                 ((and (listp next-yield)
                                       (or (eq (plist-get next-yield :interrupt) 'tool-call)
                                           (plist-get next-yield :name)))
                                  (make-macher-agent-tool-call
                                   :name (or (plist-get next-yield :name) (plist-get next-yield :target))
                                   :args (or (plist-get next-yield :args) (plist-get next-yield :payload))))
                                 (t nil))))
                        (when (and tc (macher-agent-tool-call-name tc))
                          (let ((target (macher-agent-tool-call-name tc))
                                (args (macher-agent-tool-call-args tc)))
                            (when (and context target)
                              (macher-agent-log-tool-intent context "ptc" target args)))))
                      (setq yield-val next-yield))
                  (iter-end-of-sequence (cdr err))))))))
    (if (and (bufferp target-buf) (buffer-live-p target-buf))
        (with-current-buffer target-buf
          (funcall run-eval))
      (funcall run-eval))))

(defun macher-agent-sandbox--normalize-ptc-list (ptc-spec)
  "Normalise PTC-SPEC into a list of primitive symbols or names."
  (cond
   ((null ptc-spec) nil)
   ((vectorp ptc-spec) (append ptc-spec nil))
   ((listp ptc-spec) ptc-spec)
   (t (list ptc-spec))))

(defun macher-agent-sandbox--flatten-skill-specs (items ctx target-buf known)
  "Flatten skill/preset ITEMS and `:parents' chains for PTC resolution.
Looks up symbols via `macher-agent-lookup-skill-spec' using CTX,
TARGET-BUF, and KNOWN without passing `strict-known' when KNOWN is nil."
  (let ((result nil)
        (strict (and known t)))
    (cl-labels
        ((walk (item ancestors)
           (cond
            ((null item) nil)
            ((and (consp item) (keywordp (car item)))
             (let ((parents (plist-get item :parents))
                   (exclusive (plist-get item :exclusive)))
               (if (and exclusive parents)
                   (progn
                     (push (list :exclusive t) result)
                     (dolist (parent (if (listp parents) parents (list parents)))
                       (walk parent ancestors))
                     (let ((clean (copy-sequence item)))
                       (setq clean (plist-put clean :exclusive nil))
                       (push clean result)))
                 (when parents
                   (dolist (parent (if (listp parents) parents (list parents)))
                     (walk parent ancestors)))
                 (push item result))))
            (t
             (let ((sym (macher-agent-normalise-preset-name item)))
               (when (and sym (not (memq sym ancestors)))
                 (let ((next-ancestors (cons sym ancestors)))
                   (when-let* ((spec (macher-agent-lookup-skill-spec
                                      sym ctx target-buf known strict)))
                     (let ((parents (plist-get spec :parents))
                           (exclusive (plist-get spec :exclusive)))
                       (if (and exclusive parents)
                           (progn
                             (push (list :exclusive t) result)
                             (dolist (parent (if (listp parents) parents (list parents)))
                               (walk parent next-ancestors))
                             (let ((clean (copy-sequence spec)))
                               (setq clean (plist-put clean :exclusive nil))
                               (push clean result)))
                         (when parents
                           (dolist (parent (if (listp parents) parents (list parents)))
                             (walk parent next-ancestors)))
                         (push spec result)))))))))))
      (dolist (item items)
        (walk item nil))
      (nreverse result))))

(defun macher-agent-sandbox--resolve-transmission-prims (state)
  "Resolve active PTC primitives from STATE, target buffer, skills, or context."
  (let* ((target-buf (macher-agent-transmission-state-target-buffer state))
         (target-buf-name (when (and target-buf (buffer-live-p target-buf))
                            (buffer-name target-buf)))
         (ctx (or (macher-agent-transmission-state-context state)
                  (macher-agent-resolve-context target-buf)))
         (known (macher-agent-transmission-state-known-presets state))
         (skills (macher-agent-transmission-state-skills state))
         (redirected (macher-agent-transmission-state-redirected-skill state))
         (tx-plugins (macher-agent-transmission-state-plugins state))
         (tx-sandbox (when (macher-agent-plist-p tx-plugins)
                       (plist-get tx-plugins :sandbox)))
         (tx-prims (when (macher-agent-plist-p tx-sandbox)
                     (plist-get tx-sandbox :ptc-primitives)))
         (buf-prims (when (and target-buf (buffer-live-p target-buf))
                      (with-current-buffer target-buf
                        (bound-and-true-p macher-agent-sandbox-active-ptc-primitives))))
         (ctx-prims (when (macher-agent-valid-context-p ctx)
                      (let ((sb (macher-agent-sandbox-get-state ctx target-buf-name)))
                        (when (macher-agent-plist-p sb) (plist-get sb :ptc-primitives)))))
         (skill-prims nil)
         (apply-specs
          (lambda (specs)
            (dolist (spec specs)
              (when (plist-get spec :exclusive)
                (setq tx-prims nil
                      buf-prims nil
                      ctx-prims nil
                      skill-prims nil))
              (when-let* ((p (plist-get spec :ptc-primitives)))
                (setq skill-prims
                      (append skill-prims
                              (macher-agent-sandbox--normalize-ptc-list p))))))))
    (if skills
        (funcall apply-specs
                 (macher-agent-sandbox--flatten-skill-specs skills ctx target-buf known))
      (when-let* ((active-preset (when (and target-buf (buffer-live-p target-buf))
                                   (macher-agent-current-gptel-preset target-buf)))
                  (active-spec (macher-agent-lookup-skill-spec
                                active-preset ctx target-buf known (and known t)))
                  ((not (plist-get active-spec :is-command))))
        (funcall apply-specs
                 (macher-agent-sandbox--flatten-skill-specs
                  (list active-preset) ctx target-buf known))))
    (when redirected
      (funcall apply-specs
               (macher-agent-sandbox--flatten-skill-specs
                (list redirected) ctx target-buf known)))
    (cl-delete-duplicates
     (append tx-prims
             skill-prims
             buf-prims
             ctx-prims)
     :test #'equal)))

(defun macher-agent-sandbox--sync-fsm-ptc-primitives (target-buf prims &optional ptc-tools ptc-tools-set)
  "Sync PRIMS and optional PTC-TOOLS onto the active FSM owning TARGET-BUF.
When PTC-TOOLS-SET is non-nil, also update `:ptc-tools' on FSM info."
  (when-let* ((fsm (or (when (and (bufferp target-buf) (buffer-live-p target-buf))
                         (buffer-local-value 'macher-agent-active-fsm target-buf))
                       (macher-agent-get-active-fsm))))
    (when (fboundp 'gptel-fsm-info)
      (let* ((info (gptel-fsm-info fsm))
             (fsm-buf (when (macher-agent-plist-p info) (plist-get info :buffer))))
        (when (and (macher-agent-plist-p info)
                   (or (null target-buf) (null fsm-buf) (eq fsm-buf target-buf)))
          (let ((next-info (plist-put (copy-sequence info) :ptc-primitives prims)))
            (when ptc-tools-set
              (setq next-info (plist-put next-info :ptc-tools ptc-tools)))
            (macher-agent-set-fsm-info fsm next-info)))))))

(defun macher-agent-sandbox--on-prepare-wire-prompt (fsm _temp-buf _orig-buf state &rest _args)
  "Propagate sandbox PTC state from transmission STATE onto FSM info."
  (when (and fsm state (fboundp 'gptel-fsm-info))
    (let* ((plugins (macher-agent-transmission-state-plugins state))
           (sb (when (macher-agent-plist-p plugins) (plist-get plugins :sandbox)))
           (info (gptel-fsm-info fsm)))
      (when (and (macher-agent-plist-p sb) (macher-agent-plist-p info))
        (let ((next-info (copy-sequence info)))
          (when (plist-member sb :ptc-primitives)
            (setq next-info (plist-put next-info :ptc-primitives (plist-get sb :ptc-primitives))))
          (when (plist-member sb :ptc-tools)
            (setq next-info (plist-put next-info :ptc-tools (plist-get sb :ptc-tools))))
          (macher-agent-set-fsm-info fsm next-info))))))

(defun macher-agent-sandbox-append-ptc-to-transmission (state)
  "Hydrate PTC primitives and append PTC instructions to STATE."
  (cl-check-type state macher-agent-transmission-state)
  (if (macher-agent-sandbox-ptc-only-p)
      state
    (let* ((target-buf (macher-agent-transmission-state-target-buffer state))
           (prims (macher-agent-sandbox--resolve-transmission-prims state))
           (ctx (or (macher-agent-transmission-state-context state)
                    (macher-agent-resolve-context target-buf))))
      (let ((tx-plugins (copy-sequence (macher-agent-transmission-state-plugins state))))
        (setf (macher-agent-transmission-state-plugins state)
              (plist-put tx-plugins :sandbox (list :ptc-primitives prims :ptc-tools nil))))
      (macher-agent-sandbox--sync-fsm-ptc-primitives target-buf prims nil t)
      (when prims
        (let* ((tools (macher-agent-transmission-state-tools state))
               (already-present (cl-some (lambda (tl)
                                           (let ((name (macher-agent-canonical-tool-name tl)))
                                             (and name (member name '("ptc_execution" "ptc-execution")))))
                                         tools))
               (ptc-tool (unless already-present
                           (macher-agent-sandbox--resolve-ptc-execution-tool ctx))))
          (when (and (not already-present) (macher-agent-tool-valid-p ptc-tool))
            (setq tools (append tools (list ptc-tool)))
            (setf (macher-agent-transmission-state-tools state) tools))
          (let* ((bypass-p (and (bufferp target-buf) (buffer-live-p target-buf)
                                (buffer-local-value 'macher-agent-sandbox-bypass target-buf)))
                 (compiled-ptc-block (macher-agent-sandbox--inject-ptc-prompt "" prims tools bypass-p)))
            (unless (string-empty-p compiled-ptc-block)
              (push (string-trim compiled-ptc-block)
                    (macher-agent-transmission-state-directives state))))))
      state)))

(defun macher-agent-sandbox-apply-ptc-only-to-transmission (state)
  "Strip non-PTC tools from STATE when global PTC-only mode is enabled.
All enabled tools in STATE become allow-listed PTC functions while only
`ptc_execution' remains in the declared tool list."
  (cl-check-type state macher-agent-transmission-state)
  (when (macher-agent-sandbox-ptc-only-p)
    (let* ((target-buf (macher-agent-transmission-state-target-buffer state))
           (ctx (or (macher-agent-transmission-state-context state)
                    (macher-agent-resolve-context target-buf)))
           (tools (macher-agent-transmission-state-tools state))
           (existing-ptc (cl-find-if
                          (lambda (tl)
                            (let ((nm (macher-agent-canonical-tool-name tl)))
                              (and nm (member nm '("ptc_execution" "ptc-execution")))))
                          tools))
           (allowed-tools
            (cl-loop for tl in tools
                     for resolved = (if (macher-agent-tool-valid-p tl)
                                        tl
                                      (when-let* ((nm (macher-agent-canonical-tool-name tl)))
                                        (macher-agent-resolve-tool nm nil nil ctx)))
                     for nm = (when (macher-agent-tool-valid-p resolved)
                                (macher-agent-canonical-tool-name resolved))
                     when (and nm (not (member nm '("ptc_execution" "ptc-execution"))))
                     collect resolved))
           (allowed-names
            (delete-dups
             (delq nil (mapcar #'macher-agent-canonical-tool-name allowed-tools))))
           (ptc-tool (or (when (macher-agent-tool-valid-p existing-ptc) existing-ptc)
                         (when tools
                           (macher-agent-sandbox--resolve-ptc-execution-tool ctx)))))
      (if (not (and tools (macher-agent-tool-valid-p ptc-tool)))
          (progn
            (let ((tx-plugins (copy-sequence (macher-agent-transmission-state-plugins state))))
              (setf (macher-agent-transmission-state-plugins state)
                    (plist-put tx-plugins :sandbox (list :ptc-primitives nil :ptc-tools nil :ptc-only t))))
            (macher-agent-sandbox--sync-fsm-ptc-primitives target-buf nil nil t))
        (setf (macher-agent-transmission-state-tools state) (list ptc-tool))
        (let ((tx-plugins (copy-sequence (macher-agent-transmission-state-plugins state))))
          (setf (macher-agent-transmission-state-plugins state)
                (plist-put tx-plugins :sandbox
                           (list :ptc-primitives allowed-names
                                 :ptc-tools allowed-tools
                                 :ptc-only t))))
        (macher-agent-sandbox--sync-fsm-ptc-primitives target-buf allowed-names allowed-tools t)
        (when (and (bufferp target-buf) (buffer-live-p target-buf)
                   (not (macher-agent-sandbox--transient-prompt-buffer-p target-buf ctx)))
          (with-current-buffer target-buf
            (setq-local macher-agent-sandbox-active-ptc-primitives allowed-names)
            (setq-local macher-agent-sandbox-active-ptc-tools allowed-tools))
          (when (macher-agent-valid-context-p ctx)
            (let* ((bname (buffer-name target-buf))
                   (sb (copy-sequence (macher-agent-sandbox-get-state ctx bname))))
              (setq sb (plist-put sb :ptc-primitives allowed-names))
              (setq sb (plist-put sb :ptc-tools allowed-tools))
              (macher-agent-sandbox-set-state ctx sb bname))))
        (let ((bypass-p (and (bufferp target-buf) (buffer-live-p target-buf)
                             (buffer-local-value 'macher-agent-sandbox-bypass target-buf))))
          (push (macher-agent-sandbox--inject-ptc-only-prompt bypass-p allowed-names allowed-tools)
                (macher-agent-transmission-state-directives state))))))
  state)

;;;###autoload
(cl-defmacro macher-agent-sandbox-execute-detached-ptc ((&key (buffer-name "*workspace-root*")
                                                              (reap t)
                                                              primitives
                                                              presets
                                                              on-success
                                                              on-error)
                                                        &rest script-body)
  "Execute SCRIPT-BODY as a sandboxed PTC script in a detached buffer.
BUFFER-NAME is the target workspace buffer (default \"*workspace-root*\").
When REAP is non-nil (default t), kill the buffer after completion.
PRIMITIVES lists allowed tool names, or nil to inherit from PRESETS.
PRESETS is a preset or list of presets to apply to the detached buffer.
ON-SUCCESS and ON-ERROR are single-argument callbacks."
  (declare (indent 1) (debug t))
  `(let ((root-buf (get-buffer-create ,buffer-name))
         (allowed-primitives ,primitives)
         (active-presets ,presets)
         (reap-p ,reap)
         (caller-buf (current-buffer)))
     (with-current-buffer root-buf
       (if (fboundp 'markdown-mode)
           (unless (eq major-mode 'markdown-mode)
             (markdown-mode))
         (unless (eq major-mode 'text-mode)
           (text-mode)))
       (unless (bound-and-true-p macher-agent-persistent-context)
         (setq-local macher-agent-persistent-context
                     (or (macher-agent-context-from-buffer caller-buf)
                         (macher-agent-make-context
                          :id (format "detached-%s" (macher-agent-generate-uuid))
                          :project-root default-directory))))
       (when (fboundp 'gptel-mode)
         (unless (bound-and-true-p gptel-mode)
           (gptel-mode 1)))
       (macher-agent-copy-gptel-session-vars caller-buf root-buf)
       (macher-agent-initialize-skills macher-agent-persistent-context)
       (when active-presets
         (setq-local macher-agent-presets (ensure-list active-presets))
         (macher-agent-apply-preset macher-agent-presets))
       (when allowed-primitives
         (setq-local macher-agent-sandbox-active-ptc-primitives allowed-primitives))
       (let ((script-str (prin1-to-string ',(if (> (length script-body) 1)
                                                `(progn ,@script-body)
                                              (car script-body))))
             (success-fn (or ,on-success (lambda (res) (message "PTC Success: %s" res))))
             (error-fn (or ,on-error (lambda (err) (message "PTC Error: %s" err))))
             (cleanup-fn (lambda ()
                           (when (and reap-p (buffer-live-p root-buf))
                             (macher-agent-reap-buffer root-buf)))))
         (macher-agent-sandbox-execute-ptc-script
          script-str
          macher-agent-persistent-context
          root-buf
          (lambda (res)
            (unwind-protect
                (funcall success-fn res)
              (funcall cleanup-fn)))
          (lambda (err)
            (unwind-protect
                (funcall error-fn err)
              (funcall cleanup-fn)))
          nil)))))

;;;; Sandboxed CLI Tool Builders

(defvar macher-agent-sandbox-hydrate-pipeline-function nil
  "Optional hydration pipeline function for sandboxed CLI tools.
When non-nil, invoked as (FUNC CTX RESOLVE BODY-FN) where BODY-FN
receives (SANDBOX-DIR DONE) and runs against a temporary hydrated
workspace directory.  When nil, CLI tools run directly in the
workspace root directory.")

(defun macher-agent-sandbox--resolve-cli-context (&optional explicit)
  "Resolve a valid `macher-agent-context' from EXPLICIT or active state."
  (or (and (macher-agent-valid-context-p explicit) explicit)
      (and (macher-agent-valid-context-p
            (bound-and-true-p macher-agent-persistent-context))
           (bound-and-true-p macher-agent-persistent-context))
      (macher-agent-resolve-context (current-buffer))
      (when (fboundp 'macher-agent-get-active-fsm)
        (when-let* ((fsm (macher-agent-get-active-fsm)))
          (macher-agent-resolve-context fsm)))
      (macher-agent-resolve-context nil)))

(defun macher-agent-sandbox--normalize-cli-args (raw)
  "Normalise RAW CLI arguments into a list of strings or the symbol `invalid'."
  (cond
   ((null raw) nil)
   ((stringp raw)
    (if (string-empty-p raw) nil (list raw)))
   ((vectorp raw)
    (let ((lst (append raw nil)))
      (if (cl-every #'stringp lst) lst 'invalid)))
   ((listp raw)
    (if (cl-every #'stringp raw) raw 'invalid))
   (t 'invalid)))

(defun macher-agent-sandbox--normalize-cli-cwd (ws-root raw-cwd)
  "Normalise RAW-CWD relative to WS-ROOT.
Accepts nil, \".\", workspace-relative paths, or absolute paths that
resolve inside WS-ROOT.  Returns `(REL-CWD . nil)' on success or
`(nil . ERROR-MESSAGE)' on rejection."
  (let ((clean (if (and (stringp raw-cwd)
                        (not (string-empty-p (string-trim raw-cwd))))
                   (string-trim raw-cwd)
                 "."))
        (canon-ws (file-name-as-directory
                   (file-truename (expand-file-name ws-root)))))
    (cond
     ((string= clean ".") (cons "." nil))
     ((file-name-absolute-p clean)
      (let* ((resolved (expand-file-name clean))
             (canon (file-name-as-directory
                     (if (file-exists-p resolved)
                         (file-truename resolved)
                       (let ((parent (file-name-directory
                                      (directory-file-name resolved)))
                             (leaf (file-name-nondirectory
                                    (directory-file-name resolved))))
                         (if (and parent (file-exists-p parent))
                             (expand-file-name leaf (file-truename parent))
                           resolved))))))
        (cond
         ((string= canon canon-ws) (cons "." nil))
         ((string-prefix-p canon-ws canon)
          (cons (directory-file-name (file-relative-name canon canon-ws)) nil))
         (t (cons nil (format "cwd '%s' is outside the workspace root." clean))))))
     ((string-match-p "\\(^\\|/\\)\\.\\.\\(/\\|$\\)" clean)
      (cons nil (format "Invalid workspace-relative cwd '%s'." clean)))
     (t (cons (directory-file-name clean) nil)))))

(defun macher-agent-sandbox--truncate-cli-output (text max-chars)
  "Truncate TEXT to MAX-CHARS preserving head and tail when exceeded."
  (if (and (integerp max-chars) (> max-chars 0) (> (length text) max-chars))
      (let ((half (/ max-chars 2)))
        (format "%s\n\n[... TRUNCATED %d CHARS ...]\n\n%s"
                (substring text 0 half)
                (- (length text) max-chars)
                (substring text (- (length text) half))))
    text))

(defun macher-agent-sandbox--call-cli-formatter (format-fn code output label)
  "Invoke FORMAT-FN with `(CODE OUTPUT LABEL)' or `(CODE OUTPUT)'."
  (let ((arity (ignore-errors (func-arity format-fn))))
    (if (or (eq (cdr-safe arity) 'many)
            (and (numberp (cdr-safe arity)) (>= (cdr-safe arity) 3)))
        (condition-case nil
            (funcall format-fn code output label)
          (wrong-number-of-arguments (funcall format-fn code output)))
      (funcall format-fn code output))))

(defun macher-agent-sandbox--spawn-cli-process
    (work-dir argv env-list stdin-str timeout-secs strip-ansi max-chars
              label format-fn done &optional raw-style)
  "Spawn ARGV directly in WORK-DIR without a shell and invoke DONE.
Uses ENV-LIST, optional STDIN-STR, TIMEOUT-SECS, STRIP-ANSI, MAX-CHARS,
display LABEL, optional FORMAT-FN, and RAW-STYLE.  Registers process and
timer cleanup on the active `macher-agent-cancel-scope' and isolates
late OS sentinels with per-process identity guards."
  (let* ((default-directory work-dir)
         (process-environment (append env-list process-environment))
         (out-buf (generate-new-buffer (format " *macher-cli-%s*" (car argv))))
         (scope (macher-agent-cancel-scope-current))
         (resolved nil)
         (timer nil)
         (proc nil)
         (cancel-cleanup nil))
    (setq cancel-cleanup
          (lambda ()
            (unless resolved
              (setq resolved t)
              (when (timerp timer)
                (cancel-timer timer)
                (setq timer nil))
              (when (and proc (process-live-p proc))
                (ignore-errors (kill-process proc)))
              (when (buffer-live-p out-buf)
                (kill-buffer out-buf)))))
    (if (not (macher-agent-cancel-scope-register scope cancel-cleanup))
        (when (buffer-live-p out-buf) (kill-buffer out-buf))
      (condition-case err
          (progn
            (setq proc
                  (make-process
                   :name (format "macher-cli-%s" (car argv))
                   :buffer out-buf
                   :noquery t
                   :connection-type 'pipe
                   :command argv
                   :sentinel
                   (lambda (p event)
                     (when (and (not resolved)
                                (eq p proc)
                                (memq (process-status p) '(exit signal)))
                       (setq resolved t)
                       (when (timerp timer)
                         (cancel-timer timer)
                         (setq timer nil))
                       (macher-agent-cancel-scope-unregister scope cancel-cleanup)
                       (let* ((status (process-status p))
                              (code (process-exit-status p))
                              (raw-out (if (buffer-live-p out-buf)
                                           (with-current-buffer out-buf
                                             (buffer-string))
                                         ""))
                              (stripped (if strip-ansi
                                            (ansi-color-filter-apply raw-out)
                                          raw-out))
                              (clean-out (if raw-style
                                             stripped
                                           (string-trim-right
                                            (replace-regexp-in-string "\r" "" stripped)
                                            "\n")))
                              (final-out (macher-agent-sandbox--truncate-cli-output
                                          clean-out max-chars)))
                         (when (buffer-live-p out-buf) (kill-buffer out-buf))
                         (unless (macher-agent-cancel-scope-aborted-p scope)
                           (funcall
                            done
                            (cond
                             ((functionp format-fn)
                              (let ((custom (macher-agent-sandbox--call-cli-formatter
                                             format-fn code final-out label)))
                                (if (and (eq status 'signal)
                                         (string-empty-p (string-trim (or custom ""))))
                                    (format "ERROR: %s terminated by signal (%s)."
                                            label (string-trim (or event "killed")))
                                  custom)))
                             ((eq status 'signal)
                              (format "ERROR: %s terminated by signal (%s).%s"
                                      label (string-trim (or event "killed"))
                                      (if (string-empty-p (string-trim final-out))
                                          ""
                                        (concat "\n" final-out))))
                             (raw-style
                              (if (= code 0)
                                  final-out
                                (format "ERROR (exit %d):\n%s" code final-out)))
                             ((/= code 0)
                              (format "ERROR: %s exited with code %d.\n%s"
                                      label code
                                      (if (string-empty-p final-out)
                                          "(no output)"
                                        final-out)))
                             (t
                              (format "SUCCESS: %s\n%s"
                                      label
                                      (if (string-empty-p final-out)
                                          "(no output)"
                                        final-out)))))))))))
            (when (stringp stdin-str)
              (process-send-string proc stdin-str))
            (ignore-errors (process-send-eof proc))
            (when (and (numberp timeout-secs) (> timeout-secs 0))
              (setq timer
                    (run-at-time
                     timeout-secs nil
                     (lambda ()
                       (unless resolved
                         (setq resolved t)
                         (macher-agent-cancel-scope-unregister scope cancel-cleanup)
                         (when (and proc (process-live-p proc))
                           (ignore-errors (kill-process proc)))
                         (let ((partial (if (buffer-live-p out-buf)
                                            (with-current-buffer out-buf
                                              (buffer-string))
                                          "")))
                           (when (buffer-live-p out-buf) (kill-buffer out-buf))
                           (unless (macher-agent-cancel-scope-aborted-p scope)
                             (funcall done
                                      (format "ERROR: %s timed out after %ss.%s"
                                              label timeout-secs
                                              (if (string-empty-p (string-trim partial))
                                                  ""
                                                (concat "\n" partial))))))))))))
        (error
         (unless resolved
           (setq resolved t)
           (when (timerp timer) (cancel-timer timer))
           (macher-agent-cancel-scope-unregister scope cancel-cleanup)
           (when (buffer-live-p out-buf) (kill-buffer out-buf))
           (unless (macher-agent-cancel-scope-aborted-p scope)
             (funcall done (format "ERROR: Failed to start %s: %s"
                                   label (error-message-string err))))))))))

(defun macher-agent-sandbox--validate-workdir (workdir)
  "Validate CLI WORKDIR mode and return it, signalling an error if invalid."
  (unless (memq workdir '(:vfs :empty :workspace))
    (error "Invalid :workdir %S (expected :vfs, :empty, or :workspace)" workdir))
  workdir)

(defun macher-agent-sandbox--run-in-empty-dir (target-buf finish-fn body-fn)
  "Create a disposable empty directory for TARGET-BUF and run BODY-FN.
Invokes FINISH-FN once with the result and removes the temporary
directory on completion or cancel-scope abort."
  (let* ((scope (macher-agent-cancel-scope-current target-buf))
         (raw-dir (make-temp-file "macher-empty-" t))
         (empty-dir (file-name-as-directory (file-truename raw-dir)))
         (cleaned nil)
         (cleanup-dir
          (lambda ()
            (when (and empty-dir (file-directory-p empty-dir))
              (ignore-errors (delete-directory empty-dir t)))))
         (scope-cleanup nil)
         (done
          (lambda (result)
            (unless cleaned
              (setq cleaned t)
              (macher-agent-cancel-scope-unregister scope scope-cleanup)
              (funcall cleanup-dir)
              (unless (macher-agent-cancel-scope-aborted-p scope)
                (funcall finish-fn result))))))
    (setq scope-cleanup
          (lambda ()
            (unless cleaned
              (setq cleaned t)
              (funcall cleanup-dir))))
    (if (not (macher-agent-cancel-scope-register scope scope-cleanup))
        (funcall scope-cleanup)
      (condition-case err
          (let ((default-directory empty-dir)
                (macher-agent-active-cancel-scope scope))
            (funcall body-fn empty-dir done))
        (error
         (funcall done (format "ERROR: Empty workdir execution failed: %s"
                               (error-message-string err))))))))

(defun macher-agent-sandbox--run-in-pipeline
    (ctx ws-root label workdir handoff handoff-timeout on-push resolve-fn body-fn)
  "Run BODY-FN with `(BASE-DIR DONE)' under WORKDIR for CTX and WS-ROOT.
WORKDIR is `:vfs' (hydrated CoW VFS), `:empty' (disposable empty temp
directory), or `:workspace' (real WS-ROOT).  Applies sync-then-async
handoff with LABEL, HANDOFF, HANDOFF-TIMEOUT, ON-PUSH, and RESOLVE-FN."
  (let ((target-buf (or (when (macher-agent-valid-context-p ctx)
                          (let ((ob (macher-agent-context-owner-buffer ctx)))
                            (when (and (bufferp ob) (buffer-live-p ob)) ob)))
                        (current-buffer)))
        (hydrate-fn macher-agent-sandbox-hydrate-pipeline-function))
    (pcase (macher-agent-sandbox--validate-workdir workdir)
      (:vfs
       (if (not (functionp hydrate-fn))
           (funcall resolve-fn
                    "ERROR: :workdir :vfs requires a VFS hydration pipeline (set `macher-agent-sandbox-hydrate-pipeline-function').")
         (macher-agent-async-handoff
          :buffer target-buf
          :label label
          :timeout handoff-timeout
          :callback resolve-fn
          :on-push on-push
          :kind :cli
          :handoff handoff
          :start-fn (lambda (finish-fn)
                      (funcall hydrate-fn ctx finish-fn body-fn)))))
      (:empty
       (macher-agent-async-handoff
        :buffer target-buf
        :label label
        :timeout handoff-timeout
        :callback resolve-fn
        :on-push on-push
        :kind :cli
        :handoff handoff
        :start-fn (lambda (finish-fn)
                    (macher-agent-sandbox--run-in-empty-dir
                     target-buf finish-fn body-fn))))
      (:workspace
       (macher-agent-async-handoff
        :buffer target-buf
        :label label
        :timeout handoff-timeout
        :callback resolve-fn
        :on-push on-push
        :kind :cli
        :handoff handoff
        :start-fn (lambda (finish-fn)
                    (funcall body-fn
                             (file-name-as-directory (file-truename (expand-file-name ws-root)))
                             finish-fn)))))))

;;;###autoload
(cl-defun macher-agent-sandbox-run-cli
    (command resolve-fn &key context format-fn cwd env stdin timeout
             (workdir :vfs) strip-ansi max-output-chars label (handoff :auto)
             handoff-timeout on-push)
  "Execute COMMAND asynchronously under WORKDIR (`:vfs', `:empty', `:workspace').
COMMAND is either an argv list of strings or a shell command string.
RESOLVE-FN receives the formatted output (or sync-then-async handoff
notice when exceeding `macher-agent-async-handoff-timeout').  Optional
CONTEXT, FORMAT-FN, CWD, ENV, STDIN, TIMEOUT, WORKDIR, STRIP-ANSI,
MAX-OUTPUT-CHARS, LABEL, HANDOFF, HANDOFF-TIMEOUT, and ON-PUSH customise
execution."
  (cl-check-type resolve-fn function)
  (macher-agent-sandbox--validate-workdir workdir)
  (let* ((ctx (macher-agent-sandbox--resolve-cli-context context))
         (argv (if (stringp command)
                   (list shell-file-name shell-command-switch command)
                 command))
         (eff-label (or label (if (consp argv) (car argv) "sandbox command")))
         (eff-timeout (or timeout
                          (bound-and-true-p macher-agent-sandbox-command-timeout)
                          120))
         (eff-max-chars (or max-output-chars
                            (bound-and-true-p macher-agent-max-tool-output-chars)
                            12000)))
    (cond
     ((and (not (eq workdir :empty)) (not (macher-agent-valid-context-p ctx)))
      (funcall resolve-fn "ERROR: No valid macher-agent workspace context found."))
     ((not (and (consp argv) (cl-every #'stringp argv)))
      (funcall resolve-fn "ERROR: Command must be a non-empty string or list of strings."))
     (t
      (let* ((ws-root (or (and (macher-agent-valid-context-p ctx)
                               (macher-agent-context-project-root ctx))
                          default-directory))
             (cwd-res
              (if (eq workdir :empty)
                  (let ((clean (if (stringp cwd) (string-trim cwd) "")))
                    (if (or (string-empty-p clean) (string= clean "."))
                        (cons "." nil)
                      (cons nil (format "Subdirectory '%s' is not available with :workdir :empty." clean))))
                (if (and (stringp ws-root) (file-directory-p ws-root))
                    (macher-agent-sandbox--normalize-cli-cwd ws-root cwd)
                  (cons nil "Workspace root directory is missing or invalid.")))))
        (if (null (car cwd-res))
            (funcall resolve-fn (format "ERROR: %s" (cdr cwd-res)))
          (let ((rel-cwd (car cwd-res)))
            (macher-agent-sandbox--run-in-pipeline
             ctx ws-root eff-label workdir handoff handoff-timeout on-push resolve-fn
             (lambda (base-dir done)
               (let ((work-dir (file-name-as-directory (expand-file-name rel-cwd base-dir))))
                 (if (not (file-directory-p work-dir))
                     (funcall done (format "ERROR: Subdirectory '%s' does not exist in workspace." rel-cwd))
                   (let ((env-list (cond
                                    ((functionp env) (funcall env ws-root base-dir))
                                    ((listp env) env)
                                    (t nil))))
                     (macher-agent-sandbox--spawn-cli-process
                      work-dir argv env-list stdin eff-timeout strip-ansi
                      eff-max-chars eff-label format-fn done t)))))))))))))

;;;###autoload
(cl-defun macher-agent-sandbox-cli-args
    (&key subcommand-desc subcommand-optional args-desc args-required
          cwd-desc (stdin t) no-subcommand)
  "Build a standard `gptel-make-tool' `:args' schema for allow-listed CLI tools.
SUBCOMMAND-DESC documents the subcommand argument (omitted when
NO-SUBCOMMAND is non-nil) and SUBCOMMAND-OPTIONAL marks it optional.
ARGS-DESC documents the string array `args' (required when ARGS-REQUIRED
is non-nil), CWD-DESC documents `cwd', and non-nil STDIN includes an
optional `stdin' string argument."
  (append
   (unless no-subcommand
     (list (append (list :name "subcommand"
                         :type "string"
                         :description (or subcommand-desc
                                          "Allow-listed subcommand to run."))
                   (when subcommand-optional (list :optional t)))))
   (list (append (list :name "args"
                       :type "array"
                       :items '(:type "string")
                       :description (or args-desc
                                        "Optional array of string arguments passed to the command."))
                 (unless args-required (list :optional t)))
         (list :name "cwd"
               :type "string"
               :optional t
               :description (or cwd-desc
                                "Optional subdirectory to run in (workspace-relative or workspace-rooted path; defaults to '.').")))
   (when stdin
     (list (list :name "stdin"
                 :type "string"
                 :optional t
                 :description "Optional string to feed to standard input.")))))

;;;###autoload
(cl-defun macher-agent-sandbox-make-cli-function
    (&key command allowed-subcommands default-subcommand
          (subcommand-mode :auto) base-args validate-fn
          (workdir :vfs) resolve-dir-fn before-run-fn preflight-fn env
          (timeout 120) max-output-chars (strip-ansi t) format-fn)
  "Build an async `gptel-make-tool' `:function' for an allow-listed CLI tool.
COMMAND is the executable name invoked directly without a shell.
ALLOWED-SUBCOMMANDS is the list of permitted subcommands; when
SUBCOMMAND-MODE is nil (or `:auto' with nil ALLOWED-SUBCOMMANDS), the
returned function accepts `(callback &optional args cwd stdin)' instead
of `(callback &optional subcommand args cwd stdin)'.  Optional
DEFAULT-SUBCOMMAND supplies a fallback when subcommand is omitted.
BASE-ARGS is a list of strings (or function of SUBCOMMAND and ARGS)
placed before SUBCOMMAND and ARGS.  VALIDATE-FN is called as
`(funcall VALIDATE-FN subcommand arg-list)' and returns an error string
or nil.  WORKDIR selects the execution directory: `:vfs' (default,
hydrated VFS copy), `:empty' (disposable empty temp directory), or
`:workspace' (real workspace root; trusted tools only).  RESOLVE-DIR-FN
maps `(base-dir rel-cwd subcommand)' to a working directory.
BEFORE-RUN-FN runs synchronously as `(ws-root base-dir work-dir
subcommand arg-list)' prior to launch.  PREFLIGHT-FN runs asynchronously
as `(ctx ws-root work-dir subcommand arg-list cont)' and calls
`(funcall cont err-or-nil)' to abort or proceed.  ENV is a list of
`KEY=VALUE' strings or a function `(ws-root base-dir)'.  TIMEOUT,
MAX-OUTPUT-CHARS, STRIP-ANSI, and FORMAT-FN customise process timeout,
truncation, ANSI filtering, and result formatting."
  (cl-check-type command string)
  (macher-agent-sandbox--validate-workdir workdir)
  (let ((use-subcommand (if (eq subcommand-mode :auto)
                            (not (null allowed-subcommands))
                          (and subcommand-mode t))))
    (lambda (callback &rest call-args)
      (let* ((sub-raw (when use-subcommand (nth 0 call-args)))
             (args-raw (nth (if use-subcommand 1 0) call-args))
             (cwd-raw (nth (if use-subcommand 2 1) call-args))
             (stdin-raw (nth (if use-subcommand 3 2) call-args))
             (ctx (macher-agent-sandbox--resolve-cli-context))
             (clean-sub (when use-subcommand
                          (let ((s (if (stringp sub-raw) (string-trim sub-raw) "")))
                            (if (and (string-empty-p s) (stringp default-subcommand))
                                default-subcommand
                              s))))
             (norm-args (macher-agent-sandbox--normalize-cli-args args-raw))
             (label (if (and use-subcommand clean-sub (not (string-empty-p clean-sub)))
                        (format "%s %s" command clean-sub)
                      command))
             (eff-max-chars (or max-output-chars
                                (bound-and-true-p macher-agent-max-tool-output-chars)
                                12000)))
        (cond
         ((and (not (eq workdir :empty)) (not (macher-agent-valid-context-p ctx)))
          (funcall callback "ERROR: No valid macher-agent workspace context found."))
         ((not (executable-find command))
          (funcall callback (format "ERROR: '%s' executable not found in PATH." command)))
         ((and use-subcommand (string-empty-p clean-sub))
          (funcall callback
                   (format "ERROR: %s requires a subcommand. Permitted: %s"
                           command (string-join allowed-subcommands ", "))))
         ((and use-subcommand allowed-subcommands
               (not (member clean-sub allowed-subcommands)))
          (funcall callback
                   (format "ERROR: %s subcommand '%s' is not permitted. Permitted: %s"
                           command clean-sub
                           (string-join allowed-subcommands ", "))))
         ((eq norm-args 'invalid)
          (funcall callback "ERROR: `args' must be an array/list of strings."))
         ((and stdin-raw (not (stringp stdin-raw)))
          (funcall callback "ERROR: `stdin' must be a string."))
         ((when-let* ((err-msg (and (functionp validate-fn)
                                    (funcall validate-fn clean-sub norm-args))))
            (funcall callback (format "ERROR: %s" err-msg))
            t))
         (t
          (let* ((ws-root (or (and (macher-agent-valid-context-p ctx)
                                   (macher-agent-context-project-root ctx))
                              default-directory))
                 (cwd-res
                  (if (eq workdir :empty)
                      (let ((clean (if (stringp cwd-raw) (string-trim cwd-raw) "")))
                        (if (or (string-empty-p clean) (string= clean "."))
                            (cons "." nil)
                          (cons nil (format "Subdirectory '%s' is not available with :workdir :empty." clean))))
                    (if (and (stringp ws-root) (file-directory-p ws-root))
                        (macher-agent-sandbox--normalize-cli-cwd ws-root cwd-raw)
                      (cons nil "Workspace root directory is missing or invalid.")))))
            (if (null (car cwd-res))
                (funcall callback (format "ERROR: %s" (cdr cwd-res)))
              (let* ((rel-cwd (car cwd-res))
                     (extra-base (cond
                                  ((functionp base-args)
                                   (funcall base-args clean-sub norm-args))
                                  ((listp base-args) base-args)
                                  (t nil)))
                     (argv (append (list command)
                                   extra-base
                                   (when use-subcommand (list clean-sub))
                                   norm-args))
                     (run-in-base
                      (lambda (base-dir done)
                        (let ((work-dir
                               (if (functionp resolve-dir-fn)
                                   (funcall resolve-dir-fn base-dir rel-cwd clean-sub)
                                 (let ((cand (file-name-as-directory
                                              (expand-file-name rel-cwd base-dir))))
                                   (when (file-directory-p cand) cand)))))
                          (if (not (and (stringp work-dir) (file-directory-p work-dir)))
                              (funcall done
                                       (format "ERROR: Subdirectory '%s' does not exist in workspace."
                                               rel-cwd))
                            (let ((launch
                                   (lambda ()
                                     (condition-case prep-err
                                         (progn
                                           (when (functionp before-run-fn)
                                             (funcall before-run-fn ws-root base-dir work-dir
                                                      clean-sub norm-args))
                                           (let ((env-list
                                                  (cond
                                                   ((functionp env) (funcall env ws-root base-dir))
                                                   ((listp env) (or env '("NO_COLOR=1")))
                                                   (t '("NO_COLOR=1")))))
                                             (macher-agent-sandbox--spawn-cli-process
                                              work-dir argv env-list stdin-raw timeout
                                              strip-ansi eff-max-chars label format-fn done)))
                                       (error
                                        (funcall done
                                                 (format "ERROR: %s preparation failed: %s"
                                                         label (error-message-string prep-err))))))))
                              (if (functionp preflight-fn)
                                  (condition-case pf-err
                                      (funcall preflight-fn ctx ws-root work-dir clean-sub norm-args
                                               (lambda (&optional err-msg)
                                                 (if (and (stringp err-msg)
                                                          (not (string-empty-p err-msg)))
                                                     (funcall done (format "ERROR: %s" err-msg))
                                                   (funcall launch))))
                                    (error
                                     (funcall done
                                              (format "ERROR: %s preflight failed: %s"
                                                      label (error-message-string pf-err)))))
                                (funcall launch))))))))
                (macher-agent-sandbox--run-in-pipeline
                 ctx ws-root label workdir :auto nil nil callback run-in-base))))))))))

;;;; Lifecycle & Core Hook Handlers

(defun macher-agent-sandbox--transient-prompt-buffer-p (buf ctx)
  "Return non-nil when BUF is a transient prompt-copy buffer for CTX."
  (let* ((bname (and (bufferp buf) (buffer-live-p buf) (buffer-name buf)))
         (fsm (macher-agent-get-active-fsm))
         (fsm-info (when (and fsm (fboundp 'gptel-fsm-info))
                     (ignore-errors (gptel-fsm-info fsm))))
         (fsm-buf (when (listp fsm-info) (plist-get fsm-info :buffer)))
         (owner (when (macher-agent-valid-context-p ctx)
                  (macher-agent-context-owner-buffer ctx))))
    (or (and (stringp bname) (string-prefix-p " " bname))
        (and (bufferp fsm-buf) (buffer-live-p fsm-buf) (not (eq fsm-buf buf)))
        (and (bufferp owner) (buffer-live-p owner) (not (eq owner buf))
             (not (local-variable-p 'macher-agent-persistent-context buf))))))

(defun macher-agent-sandbox--on-apply-payload (payload)
  "Apply composed `:ptc-primitives' from PAYLOAD to current buffer."
  (when (listp payload)
    (let* ((cur-buf (current-buffer))
           (cur-name (buffer-name cur-buf))
           (ctx (macher-agent-resolve-context cur-buf))
           (persist-p (and (macher-agent-valid-context-p ctx)
                           (not (macher-agent-sandbox--transient-prompt-buffer-p cur-buf ctx)))))
      (when (plist-member payload :ptc-primitives)
        (let ((prims (plist-get payload :ptc-primitives)))
          (setq-local macher-agent-sandbox-active-ptc-primitives prims)
          (when persist-p
            (let ((sb (copy-sequence (macher-agent-sandbox-get-state ctx cur-name))))
              (macher-agent-sandbox-set-state ctx (plist-put sb :ptc-primitives prims) cur-name))))))))

(defun macher-agent-sandbox--on-preset-cleared (buf ctx)
  "Clear buffer-local and CTX cached `:ptc-primitives' after preset reset.
Resets `macher-agent-sandbox-active-ptc-primitives' and
`macher-agent-sandbox-active-ptc-tools' on live BUF."
  (let ((buf-name (when (and (bufferp buf) (buffer-live-p buf))
                    (buffer-name buf))))
    (when (and (bufferp buf) (buffer-live-p buf))
      (with-current-buffer buf
        (setq-local macher-agent-sandbox-active-ptc-primitives nil)
        (setq-local macher-agent-sandbox-active-ptc-tools nil)))
    (when (macher-agent-valid-context-p ctx)
      (let ((sb (macher-agent-sandbox-get-state ctx buf-name)))
        (when (and (listp sb)
                   (or (plist-member sb :ptc-primitives)
                       (plist-member sb :ptc-tools)))
          (let ((next-sb (copy-sequence sb)))
            (setq next-sb (plist-put next-sb :ptc-primitives nil))
            (setq next-sb (plist-put next-sb :ptc-tools nil))
            (macher-agent-sandbox-set-state ctx next-sb buf-name)))))))

(defun macher-agent-sandbox--on-skill-baseline-capture (target-buf)
  "Capture buffer-local PTC primitives on TARGET-BUF before skill switch."
  (when (and (bufferp target-buf) (buffer-live-p target-buf))
    (with-current-buffer target-buf
      (unless macher-agent-sandbox--cached-baseline-set
        (setq-local macher-agent-sandbox--cached-baseline-ptc-primitives
                    (copy-sequence macher-agent-sandbox-active-ptc-primitives))
        (setq-local macher-agent-sandbox--cached-baseline-ptc-tools
                    (copy-sequence macher-agent-sandbox-active-ptc-tools))
        (setq-local macher-agent-sandbox--cached-baseline-set t)))))

(defun macher-agent-sandbox--on-skill-baseline-restore (target-buf)
  "Restore cached PTC primitives on TARGET-BUF after `use_skill' completes."
  (when (and (bufferp target-buf) (buffer-live-p target-buf))
    (with-current-buffer target-buf
      (when macher-agent-sandbox--cached-baseline-set
        (let ((restored (copy-sequence macher-agent-sandbox--cached-baseline-ptc-primitives))
              (restored-tools (copy-sequence macher-agent-sandbox--cached-baseline-ptc-tools))
              (tname (buffer-name target-buf)))
          (setq-local macher-agent-sandbox-active-ptc-primitives restored)
          (setq-local macher-agent-sandbox-active-ptc-tools restored-tools)
          (when-let* ((ctx (macher-agent-resolve-context target-buf))
                      ((macher-agent-valid-context-p ctx)))
            (let ((sb (copy-sequence (macher-agent-sandbox-get-state ctx tname))))
              (setq sb (plist-put sb :ptc-primitives restored))
              (setq sb (plist-put sb :ptc-tools restored-tools))
              (macher-agent-sandbox-set-state ctx sb tname)))
          (kill-local-variable 'macher-agent-sandbox--cached-baseline-ptc-primitives)
          (kill-local-variable 'macher-agent-sandbox--cached-baseline-ptc-tools)
          (kill-local-variable 'macher-agent-sandbox--cached-baseline-set))))))

;;;###autoload
(defun macher-agent-sandbox-install ()
  "Install sandbox execution capabilities, hooks, and pipeline steps."
  (interactive)
  (when-let* ((skills-dir (macher-agent-sandbox-skills-directory)))
    (macher-agent-register-skill-directory skills-dir))
  (add-hook 'macher-agent-apply-payload-hook #'macher-agent-sandbox--on-apply-payload)
  (add-hook 'macher-agent-preset-cleared-hook #'macher-agent-sandbox--on-preset-cleared)
  (add-hook 'macher-agent-skill-baseline-capture-hook #'macher-agent-sandbox--on-skill-baseline-capture)
  (add-hook 'macher-agent-skill-baseline-restore-hook #'macher-agent-sandbox--on-skill-baseline-restore)
  (add-hook 'macher-agent-prepare-wire-prompt-hook #'macher-agent-sandbox--on-prepare-wire-prompt)
  (setq macher-agent-evaluate-tool-forms-function #'macher-agent-sandbox-evaluate-tool-forms)
  (macher-agent-register-pipeline-step 'transmission #'macher-agent-sandbox-append-ptc-to-transmission 60)
  (macher-agent-register-pipeline-step 'transmission #'macher-agent-sandbox-apply-ptc-only-to-transmission 98)
  (macher-agent-register-pipeline-step 'preset-composition #'macher-agent-sandbox--inject-preset-ptc-tool 40)
  (macher-agent-register-pipeline-step 'context-clone #'macher-agent-sandbox--clone-context-step 20))

;;;###autoload
(defun macher-agent-sandbox-uninstall ()
  "Uninstall sandbox execution capabilities, hooks, and pipeline steps."
  (interactive)
  (when-let* ((skills-dir (macher-agent-sandbox-skills-directory)))
    (macher-agent-unregister-skill-directory skills-dir))
  (remove-hook 'macher-agent-apply-payload-hook #'macher-agent-sandbox--on-apply-payload)
  (remove-hook 'macher-agent-preset-cleared-hook #'macher-agent-sandbox--on-preset-cleared)
  (remove-hook 'macher-agent-skill-baseline-capture-hook #'macher-agent-sandbox--on-skill-baseline-capture)
  (remove-hook 'macher-agent-skill-baseline-restore-hook #'macher-agent-sandbox--on-skill-baseline-restore)
  (remove-hook 'macher-agent-prepare-wire-prompt-hook #'macher-agent-sandbox--on-prepare-wire-prompt)
  (when (eq macher-agent-evaluate-tool-forms-function #'macher-agent-sandbox-evaluate-tool-forms)
    (setq macher-agent-evaluate-tool-forms-function nil))
  (macher-agent-unregister-pipeline-step 'transmission #'macher-agent-sandbox-append-ptc-to-transmission)
  (macher-agent-unregister-pipeline-step 'transmission #'macher-agent-sandbox-apply-ptc-only-to-transmission)
  (macher-agent-unregister-pipeline-step 'preset-composition #'macher-agent-sandbox--inject-preset-ptc-tool)
  (macher-agent-unregister-pipeline-step 'context-clone #'macher-agent-sandbox--clone-context-step)
  (dolist (buf (buffer-list))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (local-variable-p 'macher-agent-sandbox--cached-baseline-set buf)
          (kill-local-variable 'macher-agent-sandbox--cached-baseline-set))
        (when (local-variable-p 'macher-agent-sandbox--cached-baseline-ptc-primitives buf)
          (kill-local-variable 'macher-agent-sandbox--cached-baseline-ptc-primitives))
        (when (local-variable-p 'macher-agent-sandbox--cached-baseline-ptc-tools buf)
          (kill-local-variable 'macher-agent-sandbox--cached-baseline-ptc-tools))))))

(add-hook 'macher-agent-install-hook #'macher-agent-sandbox-install)
(add-hook 'macher-agent-uninstall-hook #'macher-agent-sandbox-uninstall)
(when (and (boundp 'gptel-prompt-transform-functions)
           (memq #'macher-agent-fsm-hijack-transform
                 (default-value 'gptel-prompt-transform-functions)))
  (macher-agent-sandbox-install))

(provide 'macher-agent-sandbox)
;;; macher-agent-sandbox.el ends here
