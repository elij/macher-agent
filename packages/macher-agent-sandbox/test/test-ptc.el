;;; test-ptc.el --- Programmatic tool calling (PTC) sandbox evaluation -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; Specification 8: Programmatic tool calling (PTC) sandbox evaluation
;; PTC-01, PTC-02, PTC-03, PTC-04, PTC-05, PTC-06, PTC-07

;;; Code:

(unless (featurep 'macher-agent-sandbox-test-setup)
  (load (expand-file-name "macher-agent-sandbox-test-setup.el"
                          (file-name-directory (or load-file-name buffer-file-name)))
        nil t))

(require 'cl-lib)
(require 'buttercup)
(require 'macher-agent-test-helpers)
(require 'macher-agent-sandbox)

(describe "8. Programmatic tool calling (PTC) sandbox evaluation"

  (before-each
    (macher-agent-test-reset-env)
    (macher-agent-sandbox-install))

  ;; --------------------------------------------------------------------------
  ;; PTC-01
  ;; --------------------------------------------------------------------------
  (it "PTC-01: evaluates let, lambda, mapcar, mapc, vectors accurately and blocks unauthorized host functions"
    (macher-agent-test-with-git-workspace (root ctx owner-buf)
      (cl-flet ((run-ptc (code)
                  (let ((res-val nil)
                        (err-val nil))
                    (macher-agent-sandbox-execute-ptc-script
                     code ctx owner-buf
                     (lambda (val) (setq res-val val))
                     (lambda (err) (setq err-val err)))
                    (or res-val (if err-val (error "%s" (plist-get err-val :error)) nil)))))

        ;; 1. let, let*, lambda
        (let ((val (run-ptc "(let* ((a 10) (b (+ a 5))) ((lambda (x) (* x 2)) b))")))
          (expect val :to-equal 30))

        ;; 2. mapcar and mapc over lists and vectors
        (let ((val-list (run-ptc "(mapcar (lambda (x) (* x 2)) '(1 2 3))"))
              (val-vec (run-ptc "(mapcar (lambda (x) (+ x 1)) [10 20 30])")))
          (expect val-list :to-equal '(2 4 6))
          (expect val-vec :to-equal '(11 21 31)))

        ;; 3. Vector literals [...]
        (let ((vec (run-ptc "[1 2 3 4]")))
          (expect (vectorp vec) :to-be t)
          (expect vec :to-equal [1 2 3 4]))

        ;; 4. condition-case and unwind-protect
        (let ((handled (run-ptc "(condition-case err (/ 1 0) (arith-error \"caught-div-by-zero\"))")))
          (expect handled :to-equal "caught-div-by-zero"))
        (let ((unwound (run-ptc "(let ((cleaned nil)) (unwind-protect (progn 42) (setq cleaned t)))")))
          (expect unwound :to-equal 42))

        ;; 5. Attempt to call unauthorized host function (delete-file)
        (expect (run-ptc "(delete-file \"/tmp/unauthorized-file.txt\")")
                :to-throw 'error))))

  ;; --------------------------------------------------------------------------
  ;; PTC-02
  ;; --------------------------------------------------------------------------
  (it "PTC-02: supplies vector for array args in PTC whether supplied as vector or list"
    (let* ((tool (or (bound-and-true-p macher-agent-delegate-tasks-to-subagents-tool)
                     (gptel-make-tool
                      :name "delegate_tasks_to_subagents"
                      :description "Delegate"
                      :args '((:name "tasks" :type "array")))))
           ;; Calling with vector literal
           (args-from-vector (macher-agent-sandbox--resolve-positional-args
                              tool (list [(:buffer_name "sub-1")])))
           ;; Calling with list literal
           (args-from-list (macher-agent-sandbox--resolve-positional-args
                            tool (list '((:buffer_name "sub-1"))))))
      ;; Both supply a vector matching direct gptel JSON deserialisation
      (expect (vectorp (car args-from-vector)) :to-be t)
      (expect (vectorp (car args-from-list)) :to-be t)
      (expect (length (car args-from-vector)) :to-equal 1)
      (expect (length (car args-from-list)) :to-equal 1)))

  ;; --------------------------------------------------------------------------
  ;; PTC-03
  ;; --------------------------------------------------------------------------
  (it "PTC-03: suspends generator on delegate_tasks_to_subagents and resumes with raw strings"
    (macher-agent-test-with-git-workspace (root ctx owner-buf)
      (let* ((script (concat "(let* ((answers (delegate_tasks_to_subagents\n"
                             "                 (vector (list :buffer_name \"*ptc03-w1*\" :presets [\"default\"] :instructions \"Task 1\")\n"
                             "                         (list :buffer_name \"*ptc03-w2*\" :presets [\"default\"] :instructions \"Task 2\")))))\n"
                             "  (format \"Combined: %s & %s\" (car answers) (cadr answers)))\n"))
             (ptc-result nil)
             (ptc-error nil))
        (with-current-buffer owner-buf
          (setq-local macher-agent-sandbox-active-ptc-primitives '(delegate_tasks_to_subagents))
          (cl-letf (((symbol-function 'gptel-send)
                     (lambda ()
                       (let* ((cur-buf (current-buffer))
                              (tid macher-agent-current-task-id)
                              (ans (if (string-match-p "w1" (buffer-name cur-buf)) "Answer-1" "Answer-2")))
                         (macher-agent-submit-task-result ans tid macher-agent-persistent-context)))))
            (macher-agent-sandbox-execute-ptc-script
             script ctx owner-buf
             (lambda (val) (setq ptc-result val))
             (lambda (err) (setq ptc-error err)))))

        ;; Await script resumption and final combination
        (macher-agent-test-wait-until (lambda () (or ptc-result ptc-error)) 5.0)
        (expect ptc-error :to-be nil)
        (expect ptc-result :to-equal "Combined: Answer-1 & Answer-2"))))

  ;; --------------------------------------------------------------------------
  ;; PTC-04
  ;; --------------------------------------------------------------------------
  (it "PTC-04: compares tool return value in PTC (raw Elisp struct) vs gptel (presentation string)"
    (macher-agent-test-with-git-workspace (root ctx owner-buf)
      (let* ((custom-tool
              (gptel-make-tool
               :name "get_diagnostics_tool"
               :description "Retrieve diagnostics"
               :category "execution"
               :args '((:name "target" :type "string"))
               :function (macher-agent-with-presentation-context (target)
                           (let* ((native-fn (get 'custom-tool 'ptc-function))
                                  (raw (funcall native-fn target context)))
                             (format "PRESENTATION: Found %d issues for %s"
                                     (plist-get raw :count) (plist-get raw :target))))))
             (tool-fn-ptc (lambda (target &optional _context)
                            (list :target target :count 3 :status 'warning))))
        (unwind-protect
            (progn
              (put 'custom-tool 'ptc-function tool-fn-ptc)
              (put 'get_diagnostics_tool 'ptc-function tool-fn-ptc)
              (puthash "get_diagnostics_tool" custom-tool macher-agent-tools-registry)

              ;; 1. Inside PTC execution: caller receives raw Elisp data structure
              (let ((ptc-result nil))
                (with-current-buffer owner-buf
                  (let ((macher-agent-sandbox-active-ptc-primitives '(get_diagnostics_tool)))
                    (macher-agent-sandbox-execute-ptc-script
                     "(get_diagnostics_tool \"src/lib.rs\")" ctx owner-buf
                     (lambda (val) (setq ptc-result val))
                     #'ignore)))
                (expect (listp ptc-result) :to-be t)
                (expect (plist-get ptc-result :target) :to-equal "src/lib.rs")
                (expect (plist-get ptc-result :count) :to-equal 3)
                (expect (plist-get ptc-result :status) :to-equal 'warning))

              ;; 2. Via gptel: callback receives formatted presentation string
              (let ((gptel-result nil)
                    (fsm (gptel-make-fsm :info (list :macher-agent-context ctx :buffer owner-buf))))
                (cl-letf (((symbol-function 'macher-agent-get-active-fsm) (lambda () fsm)))
                  (funcall (gptel-tool-function custom-tool)
                           (lambda (res) (setq gptel-result res))
                           "src/lib.rs"))
                (expect (stringp gptel-result) :to-be t)
                (expect gptel-result :to-equal "PRESENTATION: Found 3 issues for src/lib.rs")))
          (cl-remprop 'custom-tool 'ptc-function)
          (cl-remprop 'get_diagnostics_tool 'ptc-function)
          (remhash "get_diagnostics_tool" macher-agent-tools-registry)))))

  ;; --------------------------------------------------------------------------
  ;; PTC-05
  ;; --------------------------------------------------------------------------
  (it "PTC-05: resolves allowed primitives from explicit context and target-buf despite caller buffer binding"
    (macher-agent-test-with-git-workspace (root ctx owner-buf)
      (let ((caller-buf (generate-new-buffer "*ptc-05-caller*"))
            (run-res nil)
            (exec-res nil))
        (unwind-protect
            (progn
              ;; Target buffer permits custom_math_tool
              (with-current-buffer owner-buf
                (let ((math-tool (gptel-make-tool
                                  :name "custom_math_tool"
                                  :description "Math tool"
                                  :args '((:name "x" :type "integer")))))
                  (puthash "custom_math_tool" math-tool macher-agent-tools-registry))
                (setq-local macher-agent-sandbox-active-ptc-primitives '(custom_math_tool))
                (put 'custom_math_tool 'ptc-function (lambda (x &optional _ctx) (* x 10))))

              ;; Caller buffer has different buffer-local binding (or nil)
              (with-current-buffer caller-buf
                (setq-local macher-agent-sandbox-active-ptc-primitives '(unrelated_prim))

                ;; 1. macher-agent-sandbox-run with explicit context and target-buf
                (setq run-res (macher-agent-sandbox-run
                               '(custom_math_tool 5) '(custom_math_tool) ctx owner-buf))
                (expect (macher-agent-tool-call-p run-res) :to-be t)
                (expect (macher-agent-tool-call-name run-res) :to-equal 'custom_math_tool)
                (expect (macher-agent-tool-call-args run-res) :to-equal '(5))

                ;; 2. macher-agent-sandbox-execute-ptc-script with explicit context and target-buf
                (macher-agent-sandbox-execute-ptc-script
                 "(custom_math_tool 7)" ctx owner-buf
                 (lambda (val) (setq exec-res val))
                 #'ignore
                 '(custom_math_tool)))

              (macher-agent-test-wait-until (lambda () exec-res) 5.0)
              (expect exec-res :to-equal 70))
          (cl-remprop 'custom_math_tool 'ptc-function)
          (remhash "custom_math_tool" macher-agent-tools-registry)
          (when (buffer-live-p caller-buf)
            (kill-buffer caller-buf))))))

  ;; --------------------------------------------------------------------------
  ;; PTC-06
  ;; --------------------------------------------------------------------------
  (it "PTC-06: intercepts out-of-scope tools via gptel-pre-tool-call-functions and halts script"
    (macher-agent-test-with-git-workspace (root ctx owner-buf)
      (let* ((in-scope-tool (gptel-make-tool :name "allowed_math" :description "Math"))
             (gptel-tools (list in-scope-tool))
             (fsm (gptel-make-fsm :info (list :tools (list in-scope-tool) :buffer owner-buf)))
             (macher-agent-active-fsm fsm)
             (error-received nil))
        (unwind-protect
            (progn
              (put 'forbidden_system_tool 'ptc-function (lambda () (error "SHOULD NEVER RUN")))
              (with-current-buffer owner-buf
                (setq-local gptel-pre-tool-call-functions (list #'macher-agent-enforce-tool-scope))
                (setq-local macher-agent-sandbox-active-ptc-primitives '(forbidden_system_tool))

                (macher-agent-sandbox-execute-ptc-script
                 "(forbidden_system_tool)" ctx owner-buf
                 (lambda (_val) (error "Execution should have failed"))
                 (lambda (err) (setq error-received err))
                 '(forbidden_system_tool)))

              (macher-agent-test-wait-until (lambda () error-received) 5.0)
              (expect (plist-get error-received :status) :to-equal 'error)
              (expect (plist-get error-received :error) :to-match "not accessible in this context"))
          (cl-remprop 'forbidden_system_tool 'ptc-function)))))

  ;; --------------------------------------------------------------------------
  ;; PTC-07
  ;; --------------------------------------------------------------------------
  (it "PTC-07: manages PTC state in transmission pipeline during install vs uninstall"
    (with-temp-buffer
      (let* ((orig-buf (current-buffer))
             (tool (gptel-make-tool :name "ptc_worker" :description "Worker"))
             (base-state (make-macher-agent-transmission-state
                          :target-buffer orig-buf
                          :plugins '(:sandbox (:ptc-primitives (ptc_worker)))
                          :tools (list tool))))
        (unwind-protect
            (progn
              ;; 1. Sandbox installed: primitives stored under :sandbox and PTC prompt appended to directives
              (macher-agent-sandbox-install)
              (let ((state-installed (macher-agent-sandbox-append-ptc-to-transmission
                                      (copy-macher-agent-transmission-state base-state))))
                (let ((dirs (macher-agent-transmission-state-directives state-installed))
                      (sb-plugin (plist-get (macher-agent-transmission-state-plugins state-installed) :sandbox)))
                  (expect (plist-get sb-plugin :ptc-primitives) :to-equal '(ptc_worker))
                  (expect (length dirs) :to-be-greater-than 0)
                  (expect (cl-some (lambda (d) (string-match-p "PROGRAMMATIC TOOL CALLING (PTC)" d)) dirs)
                          :to-be-truthy)))

              ;; 2. Sandbox uninstalled: transmission runs with zero sandbox state or directives
              (macher-agent-sandbox-uninstall)
              (expect (member #'macher-agent-sandbox--inject-preset-ptc-tool
                              (macher-agent-get-pipeline-steps 'preset-composition))
                      :to-be nil)
              (expect (member #'macher-agent-sandbox-append-ptc-to-transmission
                              (macher-agent-get-pipeline-steps 'transmission))
                      :to-be nil))
          (macher-agent-sandbox-install)))))

  ;; --------------------------------------------------------------------------
  ;; PTC-08: Iterative trampoline avoids max-lisp-eval-depth across deep loops
  ;; --------------------------------------------------------------------------
  (it "PTC-08: executes 200 synchronous and mixed async tool calls via trampoline without stack overflow"
    (macher-agent-test-with-git-workspace (_root ctx owner-buf)
      (let* ((sync-tool (gptel-make-tool
                         :name "ptc08_sync_inc"
                         :description "Synchronously increment an integer"
                         :category "test"
                         :args '((:name "n" :type "integer" :description "Input"))
                         :function (lambda (n) (1+ n))))
             (async-tool (gptel-make-tool
                          :name "ptc08_async_double"
                          :description "Asynchronously double an integer"
                          :category "test"
                          :async t
                          :args '((:name "n" :type "integer" :description "Input"))
                          :function (lambda (cb n)
                                      (run-at-time 0.005 nil (lambda () (funcall cb (* 2 n)))))))
             (res-sync nil)
             (err-sync nil)
             (res-mixed nil)
             (err-mixed nil))
        (with-current-buffer owner-buf
          (setq-local gptel-tools (list sync-tool async-tool))
          (setq-local macher-agent-sandbox-active-ptc-primitives
                      '(ptc08_sync_inc ptc08_async_double))
          ;; 1. 200 synchronous tool calls in a while loop (previously crashed at ~45)
          (macher-agent-sandbox-execute-ptc-script
           "(let ((i 0) (acc 0)) (while (< i 200) (setq acc (ptc08_sync_inc acc)) (setq i (1+ i))) acc)"
           ctx owner-buf
           (lambda (r) (setq res-sync r))
           (lambda (e) (setq err-sync e)))
          (expect err-sync :to-be nil)
          (expect res-sync :to-equal 200)
          ;; 2. Mixed synchronous burst -> async suspension -> synchronous burst
          (macher-agent-sandbox-execute-ptc-script
           "(let ((i 0) (acc 0)) (while (< i 60) (setq acc (ptc08_sync_inc acc)) (setq i (1+ i))) (setq acc (ptc08_async_double acc)) (setq i 0) (while (< i 60) (setq acc (ptc08_sync_inc acc)) (setq i (1+ i))) acc)"
           ctx owner-buf
           (lambda (r) (setq res-mixed r))
           (lambda (e) (setq err-mixed e)))
          (macher-agent-test-wait-until (lambda () (or res-mixed err-mixed)) 5.0)
          (expect err-mixed :to-be nil)
          (expect res-mixed :to-equal 180)))))

  ;; --------------------------------------------------------------------------
  ;; PTC-09: Global macher-ptc-only strips tools and injects discovery directive
  ;; --------------------------------------------------------------------------
  (it "PTC-09: macher-ptc-only strips enabled and auto-injected tools leaving only ptc_execution"
    (macher-agent-test-with-git-workspace (_root ctx owner-buf)
      (let* ((read-tool (gptel-make-tool
                         :name "ptc09_read"
                         :description "Read a workspace item"
                         :category "perception"
                         :args '((:name "path" :type "string" :description "Target path"))
                         :function (lambda (path) (format "READ:%s" path))))
             (write-tool (gptel-make-tool
                          :name "ptc09_write"
                          :description "Write a workspace item"
                          :category "execution"
                          :args '((:name "path" :type "string" :description "Target path")
                                  (:name "body" :type "string" :description "Content"))
                          :function (lambda (path body) (format "WROTE:%s:%s" path body))))
             (macher-ptc-only t))
        (with-current-buffer owner-buf
          (setq-local gptel-tools (list read-tool write-tool))
          ;; Simulate active subagent route so auto-enable injects submit_task_result
          (setq-local macher-agent-current-task-id "task-ptc09")
          (let* ((tx-state (macher-agent--compile-transmission-payload owner-buf nil nil nil ctx))
                 (tx-tools (macher-agent-transmission-state-tools tx-state))
                 (tx-tool-names (mapcar #'macher-agent-canonical-tool-name tx-tools))
                 (compiled (macher-agent-transmission-state-compiled-prompt tx-state))
                 (sb-plugin (plist-get (macher-agent-transmission-state-plugins tx-state) :sandbox))
                 (prims (plist-get sb-plugin :ptc-primitives))
                 (ptc-tools (plist-get sb-plugin :ptc-tools)))
            ;; Only ptc_execution is declared in transmission tools
            (expect tx-tool-names :to-equal '("ptc_execution"))
            ;; Buffer-local gptel-tools was NOT mutated/wiped
            (expect (mapcar #'gptel-tool-name gptel-tools)
                    :to-equal '("ptc09_read" "ptc09_write"))
            ;; Allow list contains buffer tools AND auto-injected submit_task_result
            (expect (member "ptc09_read" prims) :to-be-truthy)
            (expect (member "ptc09_write" prims) :to-be-truthy)
            (expect (member "submit_task_result" prims) :to-be-truthy)
            (expect (member "ptc_execution" prims) :to-be nil)
            (expect (length ptc-tools) :to-equal 3)
            ;; Compiled directive mentions discovery functions and submit_task_result core directive
            ;; but does NOT embed individual tool defun schemas
            (expect compiled :to-match "PTC-ONLY EXECUTION MODE")
            (expect compiled :to-match "list-ptc-tools")
            (expect compiled :to-match "describe-ptc-tool")
            (expect compiled :to-match "submit_task_result")
            (expect compiled :not :to-match "defun ptc09-read")
            (expect compiled :not :to-match "defun ptc09-write"))))))

  ;; --------------------------------------------------------------------------
  ;; PTC-10: Sandbox discovery and strict allow-list enforcement in PTC-only mode
  ;; --------------------------------------------------------------------------
  (it "PTC-10: discovers and executes only allow-listed tools under macher-ptc-only"
    (macher-agent-test-with-git-workspace (_root ctx owner-buf)
      (let* ((allowed-tool (gptel-make-tool
                            :name "ptc10_echo"
                            :description "Echo an input string"
                            :category "execution"
                            :args '((:name "text" :type "string" :description "Text to echo"))
                            :function (lambda (text) (format "ECHO:%s" text))))
             (blocked-tool (gptel-make-tool
                            :name "ptc10_secret"
                            :description "Secret forbidden tool"
                            :category "execution"
                            :args nil
                            :function (lambda () "SECRET")))
             (ptc-tool (macher-agent-resolve-tool "ptc_execution" nil nil ctx))
             (fsm (gptel-make-fsm :info (list :tools (list ptc-tool)
                                              :buffer owner-buf
                                              :ptc-primitives '("ptc10_echo")
                                              :ptc-tools (list allowed-tool))))
             (macher-ptc-only t)
             (macher-agent-active-fsm fsm)
             (list-res nil)
             (desc-res nil)
             (exec-res nil)
             (deny-err nil))
        (unwind-protect
            (progn
              (puthash "ptc10_secret" blocked-tool macher-agent-tools-registry)
              (with-current-buffer owner-buf
                (setq-local gptel-tools (list allowed-tool))
                (setq-local gptel-pre-tool-call-functions (list #'macher-agent-enforce-tool-scope))

                ;; 1. list-ptc-tools shows only ptc10-echo, never ptc10-secret
                (macher-agent-sandbox-execute-ptc-script
                 "(list-ptc-tools)" ctx owner-buf
                 (lambda (r) (setq list-res r)) #'ignore
                 '("ptc10_echo") (list allowed-tool))
                (expect list-res :to-match "ptc10-echo")
                (expect list-res :not :to-match "ptc10-secret")

                ;; 2. describe-ptc-tool describes allowed tool and rejects non-enabled tool
                (macher-agent-sandbox-execute-ptc-script
                 "(list (describe-ptc-tool \"ptc10-echo\") (describe-ptc-tool \"ptc10-secret\"))"
                 ctx owner-buf
                 (lambda (r) (setq desc-res r)) #'ignore
                 '("ptc10_echo") (list allowed-tool))
                (expect (car desc-res) :to-match "defun ptc10-echo")
                (expect (car desc-res) :to-match "Text to echo")
                (expect (cadr desc-res) :to-match "not enabled in this sandbox")

                ;; 3. Calling allow-listed tool succeeds even with enforce-tool-scope active
                (macher-agent-sandbox-execute-ptc-script
                 "(ptc10-echo \"hello\")" ctx owner-buf
                 (lambda (r) (setq exec-res r)) #'ignore
                 '("ptc10_echo") (list allowed-tool))
                (expect exec-res :to-equal "ECHO:hello")

                ;; 4. Calling non-allow-listed tool fails inside sandbox
                (macher-agent-sandbox-execute-ptc-script
                 "(ptc10-secret)" ctx owner-buf
                 (lambda (_r) (error "Should not succeed"))
                 (lambda (e) (setq deny-err e))
                 '("ptc10_echo") (list allowed-tool))
                (expect (plist-get deny-err :status) :to-equal 'error)
                (expect (plist-get deny-err :error) :to-match "Void or forbidden function")))
          (remhash "ptc10_secret" macher-agent-tools-registry)))))

  ;; --------------------------------------------------------------------------
  ;; PTC-11: Subagent submit_task_result works inside ptc_execution in PTC-only mode
  ;; --------------------------------------------------------------------------
  (it "PTC-11: allows subagent submit_task_result inside ptc_execution under macher-ptc-only"
    (macher-agent-test-with-git-workspace (_root ctx owner-buf)
      (let* ((macher-ptc-only t)
             (delivered nil)
             (ptc-res nil)
             (ptc-err nil))
        (with-current-buffer owner-buf
          (setq-local macher-agent-current-task-id "task-ptc11")
          (setq-local gptel-tools nil)
          ;; Compile transmission: auto-enables submit_task_result, then PTC-only moves it into sandbox
          (let* ((tx-state (macher-agent--compile-transmission-payload owner-buf nil nil nil ctx))
                 (sb (plist-get (macher-agent-transmission-state-plugins tx-state) :sandbox))
                 (prims (plist-get sb :ptc-primitives))
                 (ptc-tools (plist-get sb :ptc-tools)))
            (expect (mapcar #'macher-agent-canonical-tool-name
                            (macher-agent-transmission-state-tools tx-state))
                    :to-equal '("ptc_execution"))
            (cl-letf (((symbol-function 'macher-agent-deliver-staged-submission)
                       (lambda (_buf &optional _force)
                         (setq delivered macher-agent-task-result))))
              (macher-agent-sandbox-execute-ptc-script
               "(submit-task-result \"subagent-done\")"
               ctx owner-buf
               (lambda (r) (setq ptc-res r))
               (lambda (e) (setq ptc-err e))
               prims ptc-tools))
            (expect ptc-err :to-be nil)
            (expect ptc-res :to-match "SUCCESS")
            (expect delivered :to-equal "subagent-done"))))))

  ;; --------------------------------------------------------------------------
  ;; PTC-12: Cooperative async yielding, CPU timeout, and once-only callbacks
  ;; --------------------------------------------------------------------------
  (it "PTC-12: yields cooperatively to Emacs timers, enforces CPU budget, and fires callbacks once"
    (macher-agent-test-with-git-workspace (_root ctx owner-buf)
      (with-current-buffer owner-buf
        ;; 1. Deferred async execution yields to concurrent Emacs timers
        (let ((macher-agent-sandbox--force-async-yield t)
              (macher-agent-sandbox-time-slice-seconds 0.002)
              (timer-ran nil)
              (res nil)
              (err nil))
          (macher-agent-sandbox-execute-ptc-script
           "(let ((i 0) (acc 0)) (while (< i 3000) (setq acc (+ acc i) i (1+ i))) acc)"
           ctx owner-buf
           (lambda (r) (setq res r))
           (lambda (e) (setq err e)))
          ;; Must NOT have completed synchronously before returning control
          (expect res :to-be nil)
          (run-at-time 0 nil (lambda () (setq timer-ran t)))
          (macher-agent-test-wait-until (lambda () (or res err)) 5.0)
          (expect err :to-be nil)
          (expect res :to-equal 4498500)
          (expect timer-ran :to-be t))

        ;; 2. Infinite loop terminates cleanly on CPU budget with single error callback
        (let ((macher-agent-sandbox--force-async-yield t)
              (macher-agent-sandbox-time-slice-seconds 0.005)
              (macher-agent-sandbox-max-cpu-seconds 0.05)
              (err-count 0)
              (last-err nil))
          (macher-agent-sandbox-execute-ptc-script
           "(while t nil)"
           ctx owner-buf
           #'ignore
           (lambda (e) (setq err-count (1+ err-count) last-err e)))
          (macher-agent-test-wait-until (lambda () (> err-count 0)) 5.0)
          (sleep-for 0.03)
          (expect err-count :to-equal 1)
          (expect (plist-get last-err :error) :to-match "maximum CPU execution time"))

        ;; 3. Missing tool fires on-error exactly once (no duplicate FSM callbacks)
        (let ((err-count 0)
              (last-err nil))
          (macher-agent-sandbox-execute-ptc-script
           "(ghost-missing-tool 123)"
           ctx owner-buf
           #'ignore
           (lambda (e) (setq err-count (1+ err-count) last-err e))
           '(ghost-missing-tool))
          (expect err-count :to-equal 1)
          (expect (plist-get last-err :error) :to-match "not accessible")))))

  ;; --------------------------------------------------------------------------
  ;; PTC-13: Callback-taking ptc-function tools dispatch via async gptel-tool-function
  ;; --------------------------------------------------------------------------
  (it "PTC-13: dispatches callback-taking ptc-function tools asynchronously with padded args"
    (macher-agent-test-with-git-workspace (_root ctx owner-buf)
      (let* ((seen-args nil)
             (tool-sym 'macher-agent-ptc13-cb-tool)
             (cb-tool (gptel-make-tool
                       :name "ptc13_cb_tool"
                       :description "Async tool whose ptc-function accepts callback"
                       :category "execution"
                       :async t
                       :args '((:name "buf" :type "string")
                               (:name "cmd" :type "string" :optional t)
                               (:name "timeout" :type "number" :optional t))
                       :function (lambda (callback buf cmd timeout)
                                   (setq seen-args (list buf cmd timeout))
                                   (run-at-time 0.01 nil
                                                (lambda ()
                                                  (funcall callback (format "ok:%s:%s:%s" buf cmd timeout))))))))
        (put tool-sym 'ptc-function
             (lambda (buf &optional cmd _context _root timeout callback)
               (if (functionp callback)
                   (funcall callback (format "direct:%s:%s:%s" buf cmd timeout))
                 (error "Should not take blocking fallback without callback"))))
        (unwind-protect
            (with-current-buffer owner-buf
              (let ((res nil)
                    (err nil))
                (macher-agent-sandbox-execute-ptc-script
                 "(ptc13-cb-tool \"*eshell*\" \"ls\")"
                 ctx owner-buf
                 (lambda (r) (setq res r))
                 (lambda (e) (setq err e))
                 '("ptc13_cb_tool") (list cb-tool))
                (macher-agent-test-wait-until (lambda () (or res err)) 5.0)
                (expect err :to-be nil)
                (expect seen-args :to-equal '("*eshell*" "ls" nil))
                (expect res :to-equal "ok:*eshell*:ls:nil")))
          (cl-remprop tool-sym 'ptc-function)))))

  ;; --------------------------------------------------------------------------
  ;; PTC-14: describe-ptc-tool honours array :items and integer schema types
  ;; --------------------------------------------------------------------------
  (it "PTC-14: formats integer arrays, scalar integers, and nested array item types accurately"
    (macher-agent-test-with-git-workspace (_root ctx owner-buf)
      (let* ((typed-tool
              (gptel-make-tool
               :name "ptc14_typed"
               :description "Typed test tool."
               :args '((:name "turn_ids" :type "array" :optional t :items (:type "integer")
                              :description "Integer turn IDs")
                       (:name "tags" :type "array" :optional t :items (:type "string")
                              :description "String tags")
                       (:name "limit" :type "integer" :optional t :description "Max items")
                       (:name "items" :type "array" :optional t
                              :items (:type "object"
                                            :properties (:nums (:type "array" :items (:type "integer"))
                                                               :count (:type "integer")))))
               :function (lambda (&rest _args) "ok")))
             (desc-res nil))
        (with-current-buffer owner-buf
          (macher-agent-sandbox-execute-ptc-script
           "(describe-ptc-tool \"ptc14-typed\")"
           ctx owner-buf
           (lambda (r) (setq desc-res r)) #'ignore
           '("ptc14_typed") (list typed-tool))
          (expect desc-res :to-match "(or null (vector integer))")
          (expect desc-res :to-match "(or null (vector string))")
          (expect desc-res :to-match "(declare (type (function ((or null (vector integer)) (or null (vector string)) integer (vector ptc14-typed-items)) string)))")
          (expect desc-res :to-match ":nums (or null (vector integer))")
          (expect desc-res :to-match ":count integer")))))

  ;; --------------------------------------------------------------------------
  ;; PTC-15: gptel-abort cancels a cooperatively yielding PTC loop
  ;; --------------------------------------------------------------------------
  (it "PTC-15: gptel-abort cancels a yielding ptc_execution loop and transitions FSM to ABRT"
    (macher-agent-test-with-git-workspace (_root ctx owner-buf)
      (let* ((macher-agent-sandbox--force-async-yield t)
             (macher-agent-sandbox-time-slice-seconds 0.001)
             (aborted-cb nil)
             (abrt-handler-ran nil)
             (tool-cb-called nil)
             (fsm (gptel-make-fsm
                   :state 'TOOL
                   :info (list :buffer owner-buf
                               :callback (lambda (resp _info)
                                           (when (eq resp 'abort)
                                             (setq aborted-cb t))))
                   :handlers (list (cons 'ABRT
                                         (list (lambda (_f) (setq abrt-handler-ran t)))))))
             (macher-agent-active-fsm fsm)
             (ptc-fn (gptel-tool-function macher-agent-ptc-execution-tool)))
        (unwind-protect
            (with-current-buffer owner-buf
              (funcall ptc-fn
                       (lambda (_res) (setq tool-cb-called t))
                       "(let ((i 0)) (while (< i 500000) (setq i (1+ i))) i)")
              (expect (cl-find-if (lambda (e) (eq (cadr e) fsm)) gptel--request-alist)
                      :not :to-be nil)
              (gptel-abort owner-buf)
              (expect aborted-cb :to-be t)
              (expect abrt-handler-ran :to-be t)
              (expect (gptel-fsm-state fsm) :to-be 'ABRT)
              (expect (cl-find-if (lambda (e) (eq (cadr e) fsm)) gptel--request-alist)
                      :to-be nil)
              (expect (macher-agent-cancel-scope-active-p owner-buf) :to-be nil)
              (accept-process-output nil 0.05)
              (expect tool-cb-called :to-be nil))
          (setq gptel--request-alist
                (cl-remove-if (lambda (e) (eq (cadr e) fsm)) gptel--request-alist))
          (macher-agent-cancel-scope-abort-buffer owner-buf)))))

  ;; --------------------------------------------------------------------------
  ;; PTC-16: gptel-abort during an in-flight async child tool ignores late callback
  ;; --------------------------------------------------------------------------
  (it "PTC-16: gptel-abort cancels PTC awaiting an async tool and ignores late tool result"
    (macher-agent-test-with-git-workspace (_root ctx owner-buf)
      (let* ((saved-cb nil)
             (tool-cb-called nil)
             (slow-tool (gptel-make-tool
                         :name "ptc16_slow_tool"
                         :description "Slow async tool."
                         :async t
                         :args nil
                         :function (lambda (cb) (setq saved-cb cb))))
             (fsm (gptel-make-fsm
                   :state 'TOOL
                   :info (list :buffer owner-buf
                               :ptc-primitives '("ptc16_slow_tool")
                               :ptc-tools (list slow-tool)
                               :callback #'ignore)
                   :handlers (list (cons 'ABRT (list #'ignore)))))
             (macher-agent-active-fsm fsm)
             (ptc-fn (gptel-tool-function macher-agent-ptc-execution-tool)))
        (unwind-protect
            (with-current-buffer owner-buf
              (funcall ptc-fn
                       (lambda (_res) (setq tool-cb-called t))
                       "(ptc16-slow-tool)")
              (expect (functionp saved-cb) :to-be t)
              (let ((buf-before-abort (buffer-string)))
                (gptel-abort owner-buf)
                (expect (gptel-fsm-state fsm) :to-be 'ABRT)
                (expect (cl-find-if (lambda (e) (eq (cadr e) fsm)) gptel--request-alist)
                        :to-be nil)
                ;; Simulate late async child tool completion after abort
                (funcall saved-cb "late-result-payload")
                (accept-process-output nil 0.05)
                (expect tool-cb-called :to-be nil)
                (expect (buffer-string) :to-equal buf-before-abort)))
          (setq gptel--request-alist
                (cl-remove-if (lambda (e) (eq (cadr e) fsm)) gptel--request-alist))
          (macher-agent-cancel-scope-abort-buffer owner-buf)))))

  ;; --------------------------------------------------------------------------
  ;; PTC-17: Normal completion unregisters; one gptel-abort stops parallel PTC calls
  ;; --------------------------------------------------------------------------
  (it "PTC-17: cleans up on normal completion and cancels parallel ptc_execution calls together"
    (macher-agent-test-with-git-workspace (_root ctx owner-buf)
      (let* ((fsm-ok (gptel-make-fsm
                      :state 'TOOL
                      :info (list :buffer owner-buf :callback #'ignore)
                      :handlers (list (cons 'ABRT (list #'ignore)))))
             (ok-result nil)
             (ptc-fn (gptel-tool-function macher-agent-ptc-execution-tool)))
        (with-current-buffer owner-buf
          (let ((macher-agent-active-fsm fsm-ok))
            (funcall ptc-fn (lambda (r) (setq ok-result r)) "(+ 20 22)")))
        (expect ok-result :to-equal "42")
        (expect (cl-find-if (lambda (e) (eq (cadr e) fsm-ok)) gptel--request-alist)
                :to-be nil)
        (expect (macher-agent-cancel-scope-active-p owner-buf) :to-be nil))
      (let* ((saved-cbs nil)
             (delivered-count 0)
             (hold-tool (gptel-make-tool
                         :name "ptc17_hold"
                         :description "Hold async tool."
                         :async t
                         :args nil
                         :function (lambda (cb) (push cb saved-cbs))))
             (fsm-par (gptel-make-fsm
                       :state 'TOOL
                       :info (list :buffer owner-buf
                                   :ptc-primitives '("ptc17_hold")
                                   :ptc-tools (list hold-tool)
                                   :callback #'ignore)
                       :handlers (list (cons 'ABRT (list #'ignore)))))
             (macher-agent-active-fsm fsm-par)
             (ptc-fn (gptel-tool-function macher-agent-ptc-execution-tool)))
        (unwind-protect
            (with-current-buffer owner-buf
              (funcall ptc-fn (lambda (_r) (setq delivered-count (1+ delivered-count))) "(ptc17-hold)")
              (funcall ptc-fn (lambda (_r) (setq delivered-count (1+ delivered-count))) "(ptc17-hold)")
              (expect (length saved-cbs) :to-equal 2)
              (gptel-abort owner-buf)
              (expect (gptel-fsm-state fsm-par) :to-be 'ABRT)
              (dolist (cb saved-cbs) (funcall cb "late"))
              (accept-process-output nil 0.05)
              (expect delivered-count :to-equal 0)
              (expect (macher-agent-cancel-scope-active-p owner-buf) :to-be nil))
          (setq gptel--request-alist
                (cl-remove-if (lambda (e) (eq (cadr e) fsm-par)) gptel--request-alist))
          (macher-agent-cancel-scope-abort-buffer owner-buf)))))

  ;; --------------------------------------------------------------------------
  ;; PTC-18: Buffer-local bypass executes full host Emacs Lisp without PTC tools
  ;; --------------------------------------------------------------------------
  (it "PTC-18: macher-agent-sandbox-bypass executes native host Emacs Lisp and discovery builtins"
    (macher-agent-test-with-git-workspace (root ctx owner-buf)
      (let* ((sample-tool (gptel-make-tool
                           :name "ptc18_sample"
                           :description "Sample tool for discovery."
                           :args '((:name "x" :type "string" :description "Input."))
                           :function (lambda (x) x)))
             (res nil)
             (err nil)
             (disc-res nil)
             (err-caught nil))
        (with-current-buffer owner-buf
          (setq-local macher-agent-sandbox-bypass t)
          (setq-local ptc18-local-secret "buffer-secret-value")
          (macher-agent-sandbox-execute-ptc-script
           (format "(list (buffer-name (current-buffer))
                          ptc18-local-secret
                          (file-directory-p %S)
                          (with-temp-buffer (insert \"native-tmp\") (buffer-string))
                          (let ((default-directory %S)) default-directory))"
                   root root)
           ctx owner-buf
           (lambda (r) (setq res r))
           (lambda (e) (setq err e))
           nil (list sample-tool))
          (expect err :to-be nil)
          (expect res :to-equal
                  (list (buffer-name owner-buf)
                        "buffer-secret-value"
                        t
                        "native-tmp"
                        root))
          ;; Discovery builtins remain callable inside bypassed scripts
          (macher-agent-sandbox-execute-ptc-script
           "(list (list-ptc-tools) (describe-ptc-tool \"ptc18-sample\"))"
           ctx owner-buf
           (lambda (r) (setq disc-res r))
           (lambda (e) (setq err e))
           '("ptc18_sample") (list sample-tool))
          (expect err :to-be nil)
          (expect (car disc-res) :to-match "ptc18-sample")
          (expect (cadr disc-res) :to-match "Sample tool for discovery")
          ;; Runtime errors report cleanly via on-error
          (macher-agent-sandbox-execute-ptc-script
           "(error \"bypass-boom\")"
           ctx owner-buf
           (lambda (_s) (setq res 'unexpected))
           (lambda (e) (setq err-caught e))
           nil nil)
          (expect (plist-get err-caught :error) :to-match "bypass-boom")))))

  ;; --------------------------------------------------------------------------
  ;; PTC-19: Buffer-local bypass composes sync/async PTC tools with host Lisp
  ;; --------------------------------------------------------------------------
  (it "PTC-19: macher-agent-sandbox-bypass supports sync/async PTC tools, macros, closures, and yielding"
    (macher-agent-test-with-git-workspace (root ctx owner-buf)
      (let* ((sync-tool (gptel-make-tool
                         :name "ptc19_sync_tag"
                         :description "Tag text synchronously."
                         :args '((:name "text" :type "string" :description "Text."))
                         :function (lambda (text) (format "[%s]" text))))
             (async-tool (gptel-make-tool
                          :name "ptc19_async_fetch"
                          :description "Fetch text asynchronously."
                          :async t
                          :args '((:name "key" :type "string" :description "Key."))
                          :function (lambda (cb key)
                                      (run-at-time 0.01 nil
                                                   (lambda ()
                                                     (funcall cb (upcase key)))))))
             (tools (list sync-tool async-tool))
             (prims '("ptc19_sync_tag" "ptc19_async_fetch")))
        (with-current-buffer owner-buf
          (setq-local macher-agent-sandbox-bypass t)
          (let ((res nil) (err nil))
            (macher-agent-sandbox-execute-ptc-script
             (format "(let* ((a (ptc19-sync-tag \"alpha\"))
                            (b (ptc19-async-fetch \"beta\"))
                            (c (with-temp-buffer
                                 (insert a \":\" b)
                                 (buffer-string)))
                            (d (with-temp-buffer
                                 (insert (ptc19-async-fetch \"inner\"))
                                 (buffer-string))))
                        (list c d (file-directory-p %S) (buffer-name (current-buffer))))"
                     root)
             ctx owner-buf
             (lambda (r) (setq res r))
             (lambda (e) (setq err e))
             prims tools)
            (let ((deadline (+ (float-time) 2.0)))
              (while (and (null res) (null err) (< (float-time) deadline))
                (accept-process-output nil 0.02)))
            (expect err :to-be nil)
            (expect res :to-equal
                    (list "[alpha]:BETA" "INNER" t (buffer-name owner-buf))))
          ;; Higher-order closures, mapcar, and cl-loop calling PTC tools in bypass mode
          (let ((res nil) (err nil))
            (macher-agent-sandbox-execute-ptc-script
             "(let ((f (lambda (x) (ptc19-sync-tag x))))
                (list (mapcar f '(\"a\" \"b\"))
                      (mapcar #'ptc19-sync-tag '(\"x\" \"y\"))
                      (cl-loop for item in '(\"p\" \"q\")
                               collect (ptc19-sync-tag item))))"
             ctx owner-buf
             (lambda (r) (setq res r))
             (lambda (e) (setq err e))
             prims tools)
            (expect err :to-be nil)
            (expect res :to-equal
                    '(("[a]" "[b]") ("[x]" "[y]") ("[p]" "[q]"))))
          ;; Cooperative async-yield path works for pure bypass scripts too
          (let ((macher-agent-sandbox--force-async-yield t)
                (res nil)
                (err nil))
            (macher-agent-sandbox-execute-ptc-script
             "(with-temp-buffer (insert \"yielded-native\") (buffer-string))"
             ctx owner-buf
             (lambda (r) (setq res r))
             (lambda (e) (setq err e))
             prims tools)
            (let ((deadline (+ (float-time) 2.0)))
              (while (and (null res) (null err) (< (float-time) deadline))
                (accept-process-output nil 0.02)))
            (expect err :to-be nil)
            (expect res :to-equal "yielded-native"))))))

  ;; --------------------------------------------------------------------------
  ;; PTC-20: Non-bypass isolation, pure functions, tools, and buffer-local scope
  ;; --------------------------------------------------------------------------
  (it "PTC-20: preserves non-bypass sandbox for pure code and tools and scopes bypass buffer-locally"
    (macher-agent-test-with-git-workspace (_root ctx owner-buf)
      (let* ((other-buf (generate-new-buffer " *ptc20-sandboxed *"))
             (sync-tool (gptel-make-tool
                         :name "ptc20_double"
                         :description "Double a number."
                         :args '((:name "n" :type "integer" :description "Number."))
                         :function (lambda (n) (* 2 n)))))
        (unwind-protect
            (progn
              ;; Enable bypass ONLY in owner-buf; other-buf stays sandboxed
              (with-current-buffer owner-buf
                (setq-local macher-agent-sandbox-bypass t))
              (let ((res-bypass nil) (err-bypass nil)
                    (res-pure nil) (err-pure nil)
                    (res-tool nil) (err-tool nil)
                    (res-blocked nil) (err-blocked nil))
                ;; Bypassed buffer can call host functions
                (macher-agent-sandbox-execute-ptc-script
                 "(buffer-name (current-buffer))"
                 ctx owner-buf
                 (lambda (r) (setq res-bypass r))
                 (lambda (e) (setq err-bypass e))
                 nil nil)
                (expect err-bypass :to-be nil)
                (expect res-bypass :to-equal (buffer-name owner-buf))
                ;; Non-bypassed buffer still executes pure functions normally
                (macher-agent-sandbox-execute-ptc-script
                 "(let* ((xs '( 1 2 3))
                         (ys (mapcar (lambda (n) (* n 10)) xs)))
                    (with-temp-buffer
                      (insert (mapconcat #'number-to-string ys \",\"))
                      (buffer-string)))"
                 ctx other-buf
                 (lambda (r) (setq res-pure r))
                 (lambda (e) (setq err-pure e))
                 nil nil)
                (expect err-pure :to-be nil)
                (expect res-pure :to-equal "10,20,30")
                ;; Non-bypassed buffer still executes allowed PTC tools normally
                (macher-agent-sandbox-execute-ptc-script
                 "(+ (ptc20-double 7) (ptc20-double 14))"
                 ctx other-buf
                 (lambda (r) (setq res-tool r))
                 (lambda (e) (setq err-tool e))
                 '("ptc20_double") (list sync-tool))
                (expect err-tool :to-be nil)
                (expect res-tool :to-equal 42)
                ;; Non-bypassed buffer still blocks unauthorized host functions
                (macher-agent-sandbox-execute-ptc-script
                 "(buffer-name (current-buffer))"
                 ctx other-buf
                 (lambda (r) (setq res-blocked r))
                 (lambda (e) (setq err-blocked e))
                 nil nil)
                (expect res-blocked :to-be nil)
                (expect (plist-get err-blocked :error) :to-match "Void or forbidden function")))
          (when (buffer-live-p other-buf)
            (kill-buffer other-buf))))))

  ;; --------------------------------------------------------------------------
  ;; PTC-21: Prompt directive reflects buffer-local macher-agent-sandbox-bypass
  ;; --------------------------------------------------------------------------
  (it "PTC-21: injects bypass guidance into PTC prompts only when bypass is enabled on target buffer"
    (macher-agent-test-with-git-workspace (_root ctx owner-buf)
      (let* ((sample-tool (gptel-make-tool
                           :name "ptc21_tool"
                           :description "Sample tool."
                           :args nil
                           :function (lambda () "ok")))
             (macher-agent-sandbox-ptc-only t))
        (with-current-buffer owner-buf
          (setq-local macher-agent-sandbox-bypass nil)
          (let* ((st-off (make-macher-agent-transmission-state
                          :context ctx
                          :target-buffer owner-buf
                          :tools (list sample-tool)))
                 (_ (macher-agent-sandbox-apply-ptc-only-to-transmission st-off))
                 (dir-off (string-join (macher-agent-transmission-state-directives st-off) "\n")))
            (expect dir-off :to-match "PTC-ONLY EXECUTION MODE")
            (expect dir-off :not :to-match "Sandbox bypass is active"))
          (setq-local macher-agent-sandbox-bypass t)
          (let* ((st-on (make-macher-agent-transmission-state
                         :context ctx
                         :target-buffer owner-buf
                         :tools (list sample-tool)))
                 (_ (macher-agent-sandbox-apply-ptc-only-to-transmission st-on))
                 (dir-on (string-join (macher-agent-transmission-state-directives st-on) "\n")))
            (expect dir-on :to-match "PTC-ONLY EXECUTION MODE")
            (expect dir-on :to-match "Sandbox bypass is active"))
          ;; Standard non-PTC-only mode also reflects bypass
          (let* ((macher-agent-sandbox-ptc-only nil)
                 (macher-agent-sandbox-active-ptc-primitives '("ptc21_tool"))
                 (st-std (make-macher-agent-transmission-state
                           :context ctx
                           :target-buffer owner-buf
                           :tools (list sample-tool)))
                 (_ (macher-agent-sandbox-append-ptc-to-transmission st-std))
                 (dir-std (string-join (macher-agent-transmission-state-directives st-std) "\n")))
            (expect dir-std :to-match "PROGRAMMATIC TOOL CALLING")
            (expect dir-std :to-match "Sandbox bypass is active"))))))

  (it "PTC-22: calling-convention prompt shows quoted/list plists, warns against print/message/progn, and inlines compact arglists"
    (let* ((t1 (gptel-make-tool :name "send_message"
                                :description "Send peer message"
                                :args '((:name "buffer_name" :type "string")
                                        (:name "message" :type "string"))
                                :function #'ignore))
           (t2 (gptel-make-tool :name "submit_task_result"
                                :description "Submit"
                                :args '((:name "final_answer" :type "string"))
                                :function #'ignore))
           (prompt (macher-agent-sandbox--inject-ptc-only-prompt
                    nil '("send_message" "submit_task_result") (list t1 t2))))
      (expect prompt :to-match "(list :key")
      (expect prompt :to-match "never unquoted")
      (expect prompt :to-match "(message")
      (expect prompt :to-match "(print")
      (expect prompt :to-match "(progn")
      (expect prompt :to-match "`send-message` (buffer-name message)")
      (expect prompt :to-match "`submit-task-result` (final-answer)")
      (expect prompt :not :to-match "defun send-message")))

  (it "PTC-23: describe-ptc-tool provides VFS primitive alias hints for replaced macher tools"
    (let* ((write-reg-tool (gptel-make-tool
                            :name "write-region"
                            :description "Write to VFS"
                            :args '((:name "start" :type "string"))))
           (macher-agent-sandbox-active-ptc-tools (list write-reg-tool))
           (macher-agent-sandbox-active-ptc-primitives '("write-region"))
           (res (macher-agent-sandbox--ptc-builtin-describe-tool "write_file_in_workspace")))
      (expect res :to-match "not enabled in this sandbox")
      (expect res :to-match "write-region")))

  (it "PTC-24: resolve-positional-args rejects unknown keyword arguments cleanly"
    (let ((tool (gptel-make-tool
                 :name "submit_task_result"
                 :description "Submit"
                 :args '((:name "final_answer" :type "string")))))
      (expect (macher-agent-sandbox--resolve-positional-args
               tool '(:status "success" :summary "done"))
              :to-throw 'error)
      (expect (macher-agent-sandbox--resolve-positional-args
               tool '(:final_answer "ok"))
              :to-equal '("ok"))))

  ;; --------------------------------------------------------------------------
  ;; PTC-25: CPU budget exhaustion is uncatchable by guest condition-case
  ;; --------------------------------------------------------------------------
  (it "PTC-25: prevents guest condition-case from catching CPU budget exhaustion and aborts PTC scope"
    (macher-agent-test-with-git-workspace (_root ctx owner-buf)
      (let ((macher-agent-sandbox-max-cpu-seconds 0.03)
            (macher-agent-sandbox--force-async-yield t)
            (macher-agent-sandbox-time-slice-seconds 0.005)
            (res nil)
            (err nil))
        (with-current-buffer owner-buf
          (macher-agent-sandbox-execute-ptc-script
           "(condition-case _e (let ((i 0)) (while t (setq i (1+ i)))) (error \"swallowed\") (t \"also-swallowed\"))"
           ctx owner-buf
           (lambda (r) (setq res r))
           (lambda (e) (setq err e))))
        (macher-agent-test-wait-until (lambda () (or res err)) 5.0)
        (expect res :to-be nil)
        (expect (plist-get err :error) :to-match "exceeded maximum CPU execution time"))))

  ;; --------------------------------------------------------------------------
  ;; PTC-26: Concurrent PTC executions on same buffer isolate globals & functions
  ;; --------------------------------------------------------------------------
  (it "PTC-26: isolates globals and functions across concurrent ptc_execution calls on the same buffer"
    (macher-agent-test-with-git-workspace (_root ctx owner-buf)
      (let* ((saved-cbs nil)
             (pause-tool (gptel-make-tool
                          :name "ptc26_pause"
                          :description "Pause async tool"
                          :async t
                          :args '((:name "tag" :type "string"))
                          :function (lambda (cb tag) (push (cons tag cb) saved-cbs))))
             (res-a nil)
             (res-b nil)
             (err nil))
        (with-current-buffer owner-buf
          (macher-agent-sandbox-execute-ptc-script
           "(progn (setq shared-var \"alpha\") (defun helper () \"fn-alpha\") (ptc26-pause \"a\") (list shared-var (helper)))"
           ctx owner-buf
           (lambda (r) (setq res-a r))
           (lambda (e) (setq err e))
           '("ptc26_pause") (list pause-tool))
          (macher-agent-sandbox-execute-ptc-script
           "(progn (setq shared-var \"beta\") (defun helper () \"fn-beta\") (ptc26-pause \"b\") (list shared-var (helper)))"
           ctx owner-buf
           (lambda (r) (setq res-b r))
           (lambda (e) (setq err e))
           '("ptc26_pause") (list pause-tool))
          (expect (length saved-cbs) :to-equal 2)
          ;; Resume A after B overwrote shared-var and helper in its own scope
          (funcall (cdr (assoc "a" saved-cbs)) "ok-a")
          (funcall (cdr (assoc "b" saved-cbs)) "ok-b"))
        (expect err :to-be nil)
        (expect res-a :to-equal '("alpha" "fn-alpha"))
        (expect res-b :to-equal '("beta" "fn-beta")))))

  ;; --------------------------------------------------------------------------
  ;; PTC-27: Aborting suspended bypass with-temp-buffer closes iterator cleanly
  ;; --------------------------------------------------------------------------
  (it "PTC-27: closes suspended bypass generator via iter-close on abort so native temp buffers never leak"
    (macher-agent-test-with-git-workspace (_root ctx owner-buf)
      (let* ((saved-cb nil)
             (captured-tbuf nil)
             (wait-tool (gptel-make-tool
                         :name "ptc27_wait"
                         :description "Wait tool"
                         :async t
                         :args nil
                         :function (lambda (cb) (setq saved-cb cb)))))
        (with-current-buffer owner-buf
          (setq-local macher-agent-sandbox-bypass t)
          (let ((cancel-fn
                 (macher-agent-sandbox-execute-ptc-script
                  "(with-temp-buffer (setq captured-tbuf (current-buffer)) (insert \"temp\") (ptc27-wait))"
                  ctx owner-buf
                  #'ignore #'ignore
                  '("ptc27_wait") (list wait-tool))))
            (expect (functionp saved-cb) :to-be t)
            ;; Locate the live temp buffer allocated by native with-temp-buffer
            (let ((pre-count (length (cl-remove-if-not
                                      (lambda (b) (string-prefix-p " *temp*" (buffer-name b)))
                                      (buffer-list)))))
              (expect pre-count :to-be-greater-than 0)
              (funcall cancel-fn)
              (let ((post-count (length (cl-remove-if-not
                                         (lambda (b) (string-prefix-p " *temp*" (buffer-name b)))
                                         (buffer-list)))))
                (expect post-count :to-be-less-than pre-count))))
          (ignore captured-tbuf)))))

  ;; --------------------------------------------------------------------------
  ;; PTC-28: PTC-only prompt lists active tool names and rejects empty/nil scripts
  ;; --------------------------------------------------------------------------
  (it "PTC-28: lists active PTC function names in PTC-only prompt and rejects empty or nil ptc_execution scripts"
    (macher-agent-test-with-git-workspace (_root ctx owner-buf)
      (let* ((cargo-tool (gptel-make-tool
                          :name "cargo"
                          :description "Run cargo"
                          :args nil
                          :function (lambda () "ok")))
             (read-tool (gptel-make-tool
                         :name "read_file_in_workspace"
                         :description "Read file"
                         :args nil
                         :function (lambda () "ok")))
             (macher-agent-sandbox-ptc-only t))
        (with-current-buffer owner-buf
          (let* ((st (make-macher-agent-transmission-state
                      :context ctx
                      :target-buffer owner-buf
                      :tools (list read-tool cargo-tool)))
                 (_ (macher-agent-sandbox-apply-ptc-only-to-transmission st))
                 (dir (string-join (macher-agent-transmission-state-directives st) "\n")))
            (expect dir :to-match "CURRENTLY ENABLED PTC FUNCTIONS")
            (expect dir :to-match "supersedes any earlier")
            (expect dir :to-match "positional arguments")
            (expect dir :to-match "`cargo`")
            (expect dir :to-match "`read-file-in-workspace`"))
          ;; Empty, whitespace, and literal nil scripts must return an explicit error
          (let* ((ptc-tool (macher-agent-resolve-tool "ptc_execution" nil nil ctx))
                 (fn (gptel-tool-function ptc-tool)))
            (dolist (bad '(nil "" "   " "nil" "()" "'nil"))
              (let ((got nil))
                (funcall fn (lambda (out) (setq got out)) bad)
                (expect got :to-match "ERROR: Empty or no-op ptc_execution script"))))))))

  ;; --------------------------------------------------------------------------
  ;; PTC-29: let/let* rejects malformed multi-arg bindings instead of silent drop
  ;; --------------------------------------------------------------------------
  (it "PTC-29: rejects malformed let/let* bindings in both direct and iterator evaluators while preserving valid forms"
    (macher-agent-test-with-git-workspace (_root ctx owner-buf)
      (let* ((noop-tool (gptel-make-tool
                         :name "ptc29_ping"
                         :description "Ping tool."
                         :args nil
                         :function (lambda () "pong"))))
        (with-current-buffer owner-buf
          ;; 1. Multi-argument call accidentally placed inside let* binding slot (pure + async)
          (dolist (script '("(let* ((write-region \"x\" nil \"a.txt\")) 'ok)"
                            "(let ((foo 1 2)) foo)"
                            "(let* ((write-region \"x\" nil \"a.txt\")) (ptc29-ping))"
                            "(let ((x . 1)) x)"
                            "(let ((123 \"val\")) 'ok)"
                            "(let ((:kw 1)) 'ok)"
                            "(let 42 'ok)"))
            (let ((res nil) (err nil))
              (macher-agent-sandbox-execute-ptc-script
               script ctx owner-buf
               (lambda (r) (setq res r))
               (lambda (e) (setq err e))
               '("ptc29_ping") (list noop-tool))
              (expect res :to-be nil)
              (expect (plist-get err :error) :to-match "let")))
          ;; 2. Direct evaluator rejects malformed bindings too
          (expect (macher-agent-sandbox--eval-direct
                   '(let* ((write-region "x" nil "a.txt")) 'ok) nil)
                  :to-throw 'error)
          ;; 3. Valid let/let* forms including bare symbols and 1-element (var) lists still work
          (let ((res nil) (err nil))
            (macher-agent-sandbox-execute-ptc-script
             "(let* ((x) (y 10) z (p (ptc29-ping))) (list x y z p))"
             ctx owner-buf
             (lambda (r) (setq res r))
             (lambda (e) (setq err e))
             '("ptc29_ping") (list noop-tool))
            (expect err :to-be nil)
            (expect res :to-equal '(nil 10 nil "pong")))))))

  ;; --------------------------------------------------------------------------
  ;; PTC-30: ptc_execution truncates oversized string returns via global cap
  ;; --------------------------------------------------------------------------
  (it "PTC-30: truncates oversized ptc_execution outputs to macher-agent-max-tool-output-chars"
    (macher-agent-test-with-git-workspace (_root ctx owner-buf)
      (with-current-buffer owner-buf
        (let* ((macher-agent-max-tool-output-chars 400)
               (ptc-tool (macher-agent-resolve-tool "ptc_execution" nil nil ctx))
               (fn (gptel-tool-function ptc-tool))
               (got nil))
          (funcall fn (lambda (out) (setq got out))
                   "(concat \"HEAD_MARK_\" (make-string 2000 ?x) \"_TAIL_MARK\")")
          (expect (stringp got) :to-be t)
          (expect got :to-match "HEAD_MARK_")
          (expect got :to-match "_TAIL_MARK")
          (expect got :to-match "\\[truncated ")
          (expect (length got) :to-be-less-than 500)))))
)

(provide 'test-ptc)
;;; test-ptc.el ends here
