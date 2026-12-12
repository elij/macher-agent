;;; lean.el --- Allow-listed Lean 4 CLI tool over the hydrated VFS -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'gptel)
(require 'macher-agent-sandbox)

(setq macher-agent-lean-tool
      (gptel-make-tool
       :name "lean"
       :description "Run Lean 4 type-checking and proof verification inside the hydrated VFS without invoking a shell."
       :category "execution"
       :include nil
       :args (macher-agent-sandbox-cli-args
              :no-subcommand t
              :args-required t
              :args-desc "Lean 4 file target and optional read-only flags (for example [\"Main.lean\"] or [\"--version\"])."
              :stdin nil)
       :async t
       :function (macher-agent-sandbox-make-cli-function
                  :command "lean"
                  :subcommand-mode nil
                  :validate-fn (lambda (_sub arg-list)
                                 (cond
                                  ((null arg-list) "Expected a Lean file target or '--version'.")
                                  ((cl-some (lambda (a)
                                              (or (string-prefix-p "-o" a)
                                                  (string-prefix-p "-c" a)
                                                  (string-prefix-p "--c=" a)
                                                  (string-prefix-p "--bc=" a)
                                                  (string-prefix-p "--plugin" a)))
                                            arg-list)
                                   "Disallowed lean output or plugin flag.")
                                  (t nil))))))
