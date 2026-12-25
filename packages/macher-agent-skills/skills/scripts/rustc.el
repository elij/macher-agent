;;; rustc.el --- Read-only rustc inspection tool -*- lexical-binding: t; -*-

(require 'gptel)
(require 'macher-agent-sandbox)

(setq macher-agent-rustc-tool
      (gptel-make-tool
       :name "rustc"
       :description "Run allow-listed read-only rustc inspection commands (--version, -V, -vV, --explain CODE, --print KIND) without invoking a shell."
       :category "perception"
       :include nil
       :args (macher-agent-sandbox-cli-args
              :no-subcommand t
              :args-required t
              :args-desc "Array of read-only rustc flags, for example [\"--version\"], [\"-vV\"], [\"--explain\" \"E0432\"], or [\"--print\" \"target-list\"]."
              :stdin nil)
       :async t
       :function (macher-agent-sandbox-make-cli-function
                  :command "rustc"
                  :subcommand-mode nil
                  :workdir :empty
                  :timeout 15
                  :validate-fn (lambda (_sub arg-list)
                                 (cond
                                  ((null arg-list)
                                   "Expected at least one argument (for example --version or --explain E0432).")
                                  ((equal arg-list '("--version")) nil)
                                  ((equal arg-list '("-V")) nil)
                                  ((equal arg-list '("-vV")) nil)
                                  ((and (= (length arg-list) 2)
                                        (string= (car arg-list) "--explain")
                                        (string-match-p "\\`E[0-9]{4}\\'" (cadr arg-list)))
                                   nil)
                                  ((and (= (length arg-list) 2)
                                        (string= (car arg-list) "--print")
                                        (member (cadr arg-list)
                                                '("cfg" "sysroot" "target-libdir" "target-list" "host-tuple" "crate-name")))
                                   nil)
                                  (t
                                   "Only read-only rustc queries are permitted: --version, -V, -vV, --explain E####, or --print <kind>."))))))
