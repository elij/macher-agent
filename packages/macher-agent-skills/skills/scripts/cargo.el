;;; cargo.el --- Allow-listed Cargo CLI tool over the hydrated VFS -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'gptel)
(require 'macher-agent-sandbox)

(setq macher-agent-cargo-tool
      (gptel-make-tool
       :name "cargo"
       :description "Run allow-listed Cargo subcommands (search, info, version, check, build, test, run, clippy, fmt, tree, metadata, doc, bench) directly against the hydrated VFS without invoking a shell. Supports optional CLI args, cwd (workspace-relative or workspace-rooted path), and stdin text. Multiple cargo calls can be sequenced in a single `let*' inside `ptc_execution'."
       :category "execution"
       :include nil
       :args (macher-agent-sandbox-cli-args
              :subcommand-desc "Cargo subcommand to run. Permitted: search, info, version, check, build, test, run, clippy, fmt, tree, metadata, doc, bench."
              :args-desc "Optional array of string arguments passed to the cargo subcommand (for example [\"ical\" \"--limit\" \"5\"] for search, [\"--release\"] for build, or [\"--\" \"sample.ics\"] for run)."
              :stdin t)
       :async t
       :function (macher-agent-sandbox-make-cli-function
                  :command "cargo"
                  :allowed-subcommands '("search" "info" "version" "check" "build" "test"
                                         "run" "clippy" "fmt" "tree" "metadata" "doc" "bench")
                  :validate-fn (lambda (sub arg-list)
                                 (cond
                                  ((and (string= sub "fmt")
                                        (not (member "--check" arg-list)))
                                   "'cargo fmt' only supports read-only '--check' inside the VFS sandbox.")
                                  ((cl-some (lambda (a)
                                              (or (string-prefix-p "--config" a)
                                                  (string-prefix-p "--target-dir" a)))
                                            arg-list)
                                   "Disallowed cargo flag (--config or --target-dir).")
                                  (t nil)))
                  :env (lambda (ws-root _sandbox-dir)
                         (let ((hash (substring (secure-hash 'sha256 (expand-file-name ws-root)) 0 12)))
                           (list "CARGO_TERM_COLOR=never"
                                 "NO_COLOR=1"
                                 (concat "CARGO_TARGET_DIR="
                                         (expand-file-name (format "macher-cargo-target-%s" hash)
                                                           temporary-file-directory)))))
                  :resolve-dir-fn (lambda (sandbox-dir rel-cwd sub)
                                    (let ((base-dir (file-name-as-directory (expand-file-name rel-cwd sandbox-dir))))
                                      (cond
                                       ((not (file-directory-p base-dir)) nil)
                                       ((or (member sub '("search" "info" "version"))
                                            (file-exists-p (expand-file-name "Cargo.toml" base-dir))
                                            (not (string= rel-cwd ".")))
                                        base-dir)
                                       (t
                                        (let ((tomls (directory-files-recursively base-dir "\\`Cargo\\.toml\\'")))
                                          (if (= (length tomls) 1)
                                              (file-name-directory (car tomls))
                                            base-dir)))))))))
