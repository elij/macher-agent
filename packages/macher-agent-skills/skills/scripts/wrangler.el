;;; wrangler.el --- Allow-listed Wrangler CLI tool over the hydrated VFS -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'gptel)
(require 'macher-agent-sandbox)

(setq macher-agent-wrangler-tool
      (gptel-make-tool
       :name "wrangler"
       :description "Run allow-listed Wrangler subcommands (deploy with --dry-run, types, whoami, deployments, versions, kv, d1, r2, pages, queues, secret) directly against the hydrated VFS without invoking a shell. Mutating remote operations are blocked; `deploy` requires `--dry-run`."
       :category "execution"
       :include nil
       :args (macher-agent-sandbox-cli-args
              :subcommand-desc "Wrangler subcommand: deploy (must include --dry-run), types, whoami, deployments, versions, kv, d1, r2, pages, queues, secret."
              :args-desc "Optional array of string arguments (for example [\"--dry-run\"] for deploy, [\"list\"] for deployments, or [\"namespace\" \"list\"] for kv)."
              :stdin nil)
       :async t
       :function (macher-agent-sandbox-make-cli-function
                  :command "wrangler"
                  :allowed-subcommands '("deploy" "types" "whoami" "deployments"
                                         "versions" "kv" "d1" "r2" "pages"
                                         "queues" "secret")
                  :validate-fn (lambda (sub arg-list)
                                 (let ((pos (cl-remove-if (lambda (a) (string-prefix-p "-" a)) arg-list)))
                                   (cond
                                    ((string= sub "deploy")
                                     (unless (member "--dry-run" arg-list)
                                       "'wrangler deploy' requires '--dry-run' inside the VFS sandbox to prevent unintended live publishes."))
                                    ((string= sub "deployments")
                                     (unless (and pos (member (car pos) '("list" "status")))
                                       "Only read-only 'wrangler deployments list|status' is permitted."))
                                    ((string= sub "versions")
                                     (unless (and pos (member (car pos) '("list" "view")))
                                       "Only read-only 'wrangler versions list|view' is permitted."))
                                    ((string= sub "kv")
                                     (unless (and (>= (length pos) 2)
                                                  (member (car pos) '("namespace" "key"))
                                                  (member (cadr pos) '("list" "get")))
                                       "Only read-only 'wrangler kv namespace|key list|get' is permitted."))
                                    ((string= sub "d1")
                                     (unless (and pos (member (car pos) '("list" "info")))
                                       "Only read-only 'wrangler d1 list|info' is permitted."))
                                    ((string= sub "r2")
                                     (unless (and (>= (length pos) 2)
                                                  (string= (car pos) "bucket")
                                                  (member (cadr pos) '("list" "info")))
                                       "Only read-only 'wrangler r2 bucket list|info' is permitted."))
                                    ((string= sub "pages")
                                     (unless (and (>= (length pos) 2)
                                                  (member (car pos) '("project" "deployment"))
                                                  (string= (cadr pos) "list"))
                                       "Only read-only 'wrangler pages project|deployment list' is permitted."))
                                    ((string= sub "queues")
                                     (unless (and pos (member (car pos) '("list" "info")))
                                       "Only read-only 'wrangler queues list|info' is permitted."))
                                    ((string= sub "secret")
                                     (unless (and pos (string= (car pos) "list"))
                                       "Only read-only 'wrangler secret list' is permitted."))
                                    (t nil))))
                  :before-run-fn (lambda (ws-root sandbox-dir _work-dir _sub _args)
                                   (let ((ws-nm (expand-file-name "node_modules" ws-root))
                                         (sb-nm (expand-file-name "node_modules" sandbox-dir)))
                                     (when (and (eq system-type 'darwin)
                                                (file-directory-p ws-nm)
                                                (not (file-exists-p sb-nm)))
                                       (ignore-errors
                                         (call-process "cp" nil nil nil "-cR" ws-nm sb-nm))))))))
