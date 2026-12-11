;;; deno.el --- Allow-listed Deno CLI tool over the hydrated VFS -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'gptel)
(require 'macher-agent-sandbox)

(setq macher-agent-deno-tool
      (gptel-make-tool
       :name "deno"
       :description "Run allow-listed Deno subcommands (eval, doc, task, check, test, lint, fmt, info, run, types, version) directly against the hydrated VFS without invoking a shell. Covers TypeScript/JavaScript evaluation, module docs, tests, checks, Vite builds (`run` with [\"-q\" \"-A\" \"npm:vite\" \"build\" \"--app\"]), and short-lived deno.json tasks. Do not run long-lived servers (`start`, `dev`, `serve`, `watch`); spawn those inside `playwright_deno'."
       :category "execution"
       :include nil
       :args (macher-agent-sandbox-cli-args
              :subcommand-desc "Deno subcommand to run. Permitted: eval, doc, task, check, test, lint, fmt, info, run, types, version."
              :args-desc "Optional array of string arguments passed to the deno subcommand (for example [\"console.log(1+1)\"] for eval, [\"--filter\" \"Context\" \"./mod.ts\"] for doc, or [\"test\"] for task)."
              :stdin t)
       :async t
       :function (macher-agent-sandbox-make-cli-function
                  :command "deno"
                  :allowed-subcommands '("eval" "doc" "task" "check" "test"
                                         "lint" "fmt" "info" "run" "types" "version")
                  :validate-fn (lambda (sub arg-list)
                                 (cond
                                  ((and (string= sub "task")
                                        (cl-some (lambda (a)
                                                   (member a '("start" "dev" "serve" "watch")))
                                                 arg-list))
                                   "Long-lived server or watch Deno tasks (start, dev, serve, watch) block the VFS sandbox. Spawn them inside playwright_deno on an ephemeral port.")
                                  ((and (string= sub "fmt")
                                        (not (member "--check" arg-list)))
                                   "'deno fmt' only supports read-only '--check' inside the VFS sandbox.")
                                  ((and (string= sub "run")
                                        (cl-some (lambda (a)
                                                   (or (string= a "--watch")
                                                       (string-prefix-p "--watch=" a)))
                                                 arg-list))
                                   "Long-lived '--watch' mode is not permitted in the VFS sandbox.")
                                  (t nil)))
                  :before-run-fn (lambda (ws-root sandbox-dir _work-dir _sub _args)
                                   (let ((ws-nm (expand-file-name "node_modules" ws-root))
                                         (sb-nm (expand-file-name "node_modules" sandbox-dir)))
                                     (when (and (eq system-type 'darwin)
                                                (file-directory-p ws-nm)
                                                (not (file-exists-p sb-nm)))
                                       (ignore-errors
                                         (call-process "cp" nil nil nil "-cR" ws-nm sb-nm))))))))
