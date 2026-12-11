;;; rustup.el --- Read-only Rustup toolchain inspection tool -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'gptel)
(require 'macher-agent-sandbox)

(setq macher-agent-rustup-tool
      (gptel-make-tool
       :name "rustup"
       :description "Run read-only rustup inspection commands (show, toolchain list, target list, component list, override list, which, check, help) against the hydrated VFS without invoking a shell."
       :category "perception"
       :include nil
       :args (macher-agent-sandbox-cli-args
              :subcommand-desc "Read-only rustup subcommand: show, toolchain, target, component, override, which, check, help."
              :args-desc "Optional array of arguments (for example [\"list\"] for toolchain, [\"list\" \"--installed\"] for target/component, or [\"cargo\"] for which)."
              :stdin nil)
       :async t
       :function (macher-agent-sandbox-make-cli-function
                  :command "rustup"
                  :allowed-subcommands '("show" "toolchain" "target" "component"
                                         "override" "which" "check" "help")
                  :timeout 30
                  :validate-fn (lambda (sub arg-list)
                                 (let ((pos (cl-remove-if (lambda (a) (string-prefix-p "-" a)) arg-list)))
                                   (cond
                                    ((member sub '("toolchain" "target" "component" "override"))
                                     (unless (and pos (string= (car pos) "list"))
                                       (format "Only read-only 'rustup %s list' is permitted." sub)))
                                    ((and (string= sub "show")
                                          (cl-some (lambda (a) (string= a "--install")) arg-list))
                                     "Mutating flags are not permitted for 'rustup show'.")
                                    (t nil)))))))
