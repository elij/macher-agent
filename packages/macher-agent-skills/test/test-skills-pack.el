;;; test-skills-pack.el --- Tests for macher-agent-skills package -*- lexical-binding: t; -*-

(unless (featurep 'macher-agent-skills-test-setup)
  (load (expand-file-name "macher-agent-skills-test-setup.el"
                          (file-name-directory (or load-file-name buffer-file-name)))
        nil t))

(describe "macher-agent-skills package"
  (it "SKLP-01: install and uninstall manage plugin skill directory idempotently"
    (let ((macher-agent-plugin-skill-directories nil)
          (macher-agent-install-hook nil))
      (macher-agent-skills-install)
      (macher-agent-skills-install)
      (expect (length macher-agent-plugin-skill-directories) :to-equal 1)
      (expect (member (file-name-as-directory (expand-file-name macher-agent-skills-directory))
                      macher-agent-plugin-skill-directories)
              :to-be-truthy)
      (macher-agent-skills-uninstall)
      (expect macher-agent-plugin-skill-directories :to-be nil)))

  (it "SKLP-02: discovers bundled skills and list_available_presets without removed presets or monitor tools"
    (let ((macher-agent-plugin-skill-directories nil)
          (macher-agent-skill-directories nil)
          (macher-agent-install-hook nil)
          (gptel--known-tools nil)
          (gptel--known-presets nil)
          (gptel-directives nil)
          (macher-agent-global-skills-alist nil)
          (macher-agent-tools-registry (make-hash-table :test 'equal)))
      (unwind-protect
          (progn
            (macher-agent-skills-install)
            (macher-agent-initialize-skills)
            (dolist (sym '(ratchet-router
                           ratchet-synthesiser
                           plan
                           swarm
                           swarm-verifier
                           skill-creator
                           skill-converter
                           tool-creator
                           inkscape-multipage-presentation))
              (expect (assq sym macher-agent-global-skills-alist) :to-be-truthy))
            (dolist (removed '(macher-agent-worker worker
                               macher-agent-plan macher-agent-router macher-agent-synthesiser
                               compact swarm-monitor))
              (expect (assq removed macher-agent-global-skills-alist) :to-be nil))
            (expect (gethash "swarm_watch" macher-agent-tools-registry) :to-be nil)
            (expect (gethash "swarm_nudge" macher-agent-tools-registry) :to-be nil)
            (expect (gethash "list_available_presets" macher-agent-tools-registry) :to-be-truthy)
            (let* ((gptel--known-presets
                    (append
                     (list (cons 'sklp-append-preset
                                 (list :description "Append test"
                                       :tools '(:append ("tool_alpha" "tool_beta"))))
                           (cons 'sklp-fn-preset
                                 (list :description "Dynamic test"
                                       :tools (list :function #'identity))))
                     gptel--known-presets))
                   (out (funcall (get 'macher-agent-list-available-presets-tool 'ptc-function) nil nil nil)))
              (expect out :to-match "- plan ")
              (expect out :to-match "- swarm ")
              (expect out :to-match "- ratchet-router ")
              (expect out :to-match "- sklp-append-preset .*tools: tool_alpha, tool_beta")
              (expect out :not :to-match "tools: :append")
              (expect out :to-match "- sklp-fn-preset .*tools: <dynamic>")
              (expect out :not :to-match "tools: :function")))
        (macher-agent-skills-uninstall))))

  (it "SKLP-03: git.el runs read-only commands in :workspace, rejects mutating args, and blocks dirty tracked VFS via async preflight"
    (require 'macher-agent-sandbox)
    (require 'macher-agent-vfs)
    (macher-agent-test-reset-env)
    (macher-agent-sandbox-install)
    (macher-agent-vfs-install)
    (macher-agent-skills-install)
    (macher-agent-test-with-git-workspace
        (_root ctx owner-buf
               '(("README.md" . "# Repo\nInitial line.\n")))
      (unwind-protect
          (with-current-buffer owner-buf
            (macher-agent-initialize-skills ctx)
            (let* ((git-tool (macher-agent-resolve-tool "git" nil nil ctx))
                   (run-git
                    (lambda (&rest args)
                      (let ((res nil) (t0 (float-time)))
                        (apply (gptel-tool-function git-tool)
                               (lambda (r) (setq res r))
                               args)
                        (while (and (null res) (< (- (float-time) t0) 5))
                          (accept-process-output nil 0.02)
                          (sleep-for 0.02))
                        res))))
              (expect (macher-agent-tool-valid-p git-tool) :to-be t)

              ;; 1. Read-only status and log succeed directly in workspace root
              (let ((st (funcall run-git "status" ["--short"]))
                    (lg (funcall run-git "log" ["-n" "1" "--oneline"])))
                (expect st :to-match "SUCCESS: git status")
                (expect lg :to-match "SUCCESS: git log")
                (expect lg :to-match "Initial commit"))

              ;; 2. Disallowed subcommands and mutating/dangerous flags rejected
              (expect (funcall run-git "push" nil) :to-match "not permitted")
              (expect (funcall run-git "commit" ["-m" "bad"]) :to-match "not permitted")
              (expect (funcall run-git "branch" ["-D" "main"]) :to-match "Mutating 'git branch'")
              (expect (funcall run-git "config" ["--add" "user.name" "x"]) :to-match "Mutating 'git config'")
              (expect (funcall run-git "diff" ["--output=/tmp/out"]) :to-match "Disallowed git flag")

              ;; 3. Untracked VFS file does NOT block git status, while dirty tracked README.md triggers preflight refusal
              (macher-agent-vfs-update-context-file ctx "untracked_draft.txt" "hello\n")
              (expect (funcall run-git "status" ["--short"]) :to-match "SUCCESS: git status")

              (macher-agent-vfs-update-context-file ctx "README.md" "# Repo\nModified in VFS.\n")
              (let ((refused (funcall run-git "status" ["--short"])))
                (expect refused :to-match "Refusing to run 'git status'")
                (expect refused :to-match "README\\.md"))))
        (macher-agent-skills-uninstall)
        (macher-agent-vfs-uninstall)
        (macher-agent-sandbox-uninstall))))

  (it "SKLP-04: rustc.el validates allow-listed read-only flags and enforces :workdir :empty"
    (require 'macher-agent-sandbox)
    (macher-agent-test-reset-env)
    (macher-agent-sandbox-install)
    (macher-agent-skills-install)
    (macher-agent-test-with-git-workspace (_root ctx owner-buf)
      (unwind-protect
          (with-current-buffer owner-buf
            (macher-agent-initialize-skills ctx)
            (let* ((rustc-tool (macher-agent-resolve-tool "rustc" nil nil ctx))
                   (run-rustc
                    (lambda (&rest args)
                      (let ((res nil) (t0 (float-time)))
                        (apply (gptel-tool-function rustc-tool)
                               (lambda (r) (setq res r))
                               args)
                        (while (and (null res) (< (- (float-time) t0) 5))
                          (accept-process-output nil 0.02)
                          (sleep-for 0.02))
                        res))))
              (expect (macher-agent-tool-valid-p rustc-tool) :to-be t)
              ;; Rejects non-read-only args
              (expect (funcall run-rustc ["src/main.rs"]) :to-match "Only read-only rustc queries")
              ;; Rejects subdirectory cwd under :workdir :empty
              (expect (funcall run-rustc ["--version"] "sub")
                      :to-match "not available with :workdir :empty")))
        (macher-agent-skills-uninstall)
        (macher-agent-sandbox-uninstall)))))
;;; test-skills-pack.el ends here
