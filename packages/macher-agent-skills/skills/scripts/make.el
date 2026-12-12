;;; make.el --- Allow-listed Make CLI tool over the hydrated VFS -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'gptel)
(require 'macher-agent-sandbox)

(setq macher-agent-make-tool
      (gptel-make-tool
       :name "make"
       :description "Run allow-listed Makefile targets (all, test, check, build, lint, compile, checkdoc, package-lint, fmt-check, doc, clean) against the hydrated VFS without invoking a shell."
       :category "execution"
       :include nil
       :args (macher-agent-sandbox-cli-args
              :subcommand-desc "Allowed Make target: all, test, check, build, lint, compile, checkdoc, package-lint, fmt-check, doc, clean (defaults to 'all')."
              :subcommand-optional t
              :args-desc "Optional array of extra read-only Make flags (for example [\"-n\"] or [\"EMACS=emacs\"])."
              :stdin nil)
       :async t
       :function (macher-agent-sandbox-make-cli-function
                  :command "make"
                  :allowed-subcommands '("all" "test" "check" "build" "lint"
                                         "compile" "checkdoc" "package-lint"
                                         "fmt-check" "doc" "clean")
                  :default-subcommand "all"
                  :validate-fn (lambda (_sub arg-list)
                                 (when (cl-some (lambda (a)
                                                  (or (string-prefix-p "-f" a)
                                                      (string-prefix-p "--file" a)
                                                      (string-prefix-p "-C" a)
                                                      (string-prefix-p "--directory" a)
                                                      (string-prefix-p "--eval" a)))
                                                arg-list)
                                   "Disallowed make flag (-f, -C, or --eval); use `cwd' instead.")))))
