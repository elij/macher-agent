;;; ruskel.el --- Rust public API skeleton inspector over crates.io and VFS -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'gptel)
(require 'macher-agent-sandbox)

(setq macher-agent-ruskel-tool
      (gptel-make-tool
       :name "ruskel"
       :description "Inspect the exact public Rust API skeleton (modules, structs, fields, traits, functions) of a crates.io crate (for example [\"ical@0.11.0\"] or [\"--search\" \"Parser\" \"ical@0.11.0\"]) or a local module in the hydrated VFS without invoking a shell."
       :category "perception"
       :include nil
       :args (macher-agent-sandbox-cli-args
              :no-subcommand t
              :args-required t
              :args-desc "Target crate or Rust item path plus optional read-only flags (--list, --search QUERY, --private, --auto-impls, --all-features, --features FEATS, --bin NAME), for example [\"ical@0.11.0\"] or [\"--list\" \"ical@0.11.0\"]."
              :stdin nil)
       :async t
       :function (macher-agent-sandbox-make-cli-function
                  :command "ruskel"
                  :subcommand-mode nil
                  :base-args '("--color" "never" "--no-page" "--no-frontmatter")
                  :max-output-chars 28000
                  :timeout 60
                  :validate-fn (lambda (_sub arg-list)
                                 (let ((allowed-flags '("--list" "--private" "--auto-impls" "--all-features"
                                                        "--no-default-features" "--offline" "--direct-match-only"
                                                        "--search-case-sensitive" "--raw" "--version"))
                                       (value-flags '("--search" "--search-spec" "--features" "--bin"))
                                       (expect-val nil)
                                       (bad nil))
                                   (dolist (a arg-list)
                                     (cond
                                      (bad nil)
                                      (expect-val (setq expect-val nil))
                                      ((member a allowed-flags) nil)
                                      ((member a value-flags) (setq expect-val t))
                                      ((string-prefix-p "-" a)
                                       (setq bad (format "Disallowed ruskel flag '%s'." a)))
                                      ((not (string-match-p "\\`[A-Za-z0-9_@.:/-]+\\'" a))
                                       (setq bad (format "Invalid ruskel target '%s'." a)))))
                                   (cond
                                    (bad bad)
                                    (expect-val "Missing value for ruskel option.")
                                    ((null arg-list) "Expected a ruskel target (for example 'ical@0.11.0').")
                                    (t nil))))
                  :resolve-dir-fn (lambda (sandbox-dir rel-cwd _sub)
                                    (let ((base-dir (file-name-as-directory (expand-file-name rel-cwd sandbox-dir))))
                                      (cond
                                       ((not (file-directory-p base-dir)) nil)
                                       ((or (file-exists-p (expand-file-name "Cargo.toml" base-dir))
                                            (not (string= rel-cwd ".")))
                                        base-dir)
                                       (t
                                        (let ((tomls (directory-files-recursively base-dir "\\`Cargo\\.toml\\'")))
                                          (if (= (length tomls) 1)
                                              (file-name-directory (car tomls))
                                            base-dir)))))))))
