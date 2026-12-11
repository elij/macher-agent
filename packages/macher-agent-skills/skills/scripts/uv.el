;;; uv.el --- Allow-listed uv Python CLI tool over the hydrated VFS -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'gptel)
(require 'macher-agent-sandbox)

(setq macher-agent-uv-tool
      (gptel-make-tool
       :name "uv"
       :description "Run allow-listed uv Python subcommands (run, tree, check, format --check, audit, export, version, python list/find, pip list/show/tree/check/compile, workspace list/dir, build) directly against the hydrated VFS without invoking a shell. Supports optional CLI args, cwd, and stdin text."
       :category "execution"
       :include nil
       :args (macher-agent-sandbox-cli-args
              :subcommand-desc "uv subcommand to run. Permitted: run, tree, check, format, audit, export, version, python, pip, workspace, build, self (version only)."
              :args-desc "Optional array of string arguments passed to uv (for example [\"pytest\"] or [\"python\" \"-c\" \"print(1)\"] for run, [\"--check\"] for format, or [\"list\"] for pip)."
              :stdin t)
       :async t
       :function (macher-agent-sandbox-make-cli-function
                  :command "uv"
                  :allowed-subcommands '("run" "tree" "check" "format" "audit"
                                         "export" "version" "python" "pip"
                                         "workspace" "build" "self")
                  :validate-fn (lambda (sub arg-list)
                                 (let ((pos (cl-remove-if (lambda (a) (string-prefix-p "-" a)) arg-list)))
                                   (cond
                                    ((and (string= sub "format")
                                          (not (member "--check" arg-list)))
                                     "'uv format' only supports read-only '--check' inside the VFS sandbox.")
                                    ((string= sub "python")
                                     (unless (and pos (member (car pos) '("list" "find")))
                                       "Only read-only 'uv python list|find' is permitted."))
                                    ((string= sub "pip")
                                     (unless (and pos (member (car pos) '("list" "show" "tree" "check" "compile")))
                                       "Only read-only 'uv pip list|show|tree|check|compile' is permitted."))
                                    ((string= sub "self")
                                     (unless (and pos (string= (car pos) "version"))
                                       "Only read-only 'uv self version' is permitted."))
                                    ((string= sub "workspace")
                                     (unless (and pos (member (car pos) '("list" "dir")))
                                       "Only read-only 'uv workspace list|dir' is permitted."))
                                    ((and (string= sub "run")
                                          (cl-some (lambda (a)
                                                     (or (member a '("--watch" "ipython" "jupyter"))
                                                         (string-prefix-p "--watch=" a)))
                                                   arg-list))
                                     "Interactive or watch-mode commands are not permitted in 'uv run'.")
                                    (t nil)))))))
