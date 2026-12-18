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

  (it "SKLP-02: discovers bundled skills, swarm tools, and list_available_presets without removed worker preset"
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
                           swarm-monitor
                           skill-creator
                           skill-converter
                           tool-creator
                           inkscape-multipage-presentation))
              (expect (assq sym macher-agent-global-skills-alist) :to-be-truthy))
            (dolist (removed '(macher-agent-worker worker
                               macher-agent-plan macher-agent-router macher-agent-synthesiser
                               compact))
              (expect (assq removed macher-agent-global-skills-alist) :to-be nil))
            (expect (gethash "swarm_watch" macher-agent-tools-registry) :to-be-truthy)
            (expect (gethash "swarm_nudge" macher-agent-tools-registry) :to-be-truthy)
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
        (macher-agent-skills-uninstall)))))
;;; test-skills-pack.el ends here
