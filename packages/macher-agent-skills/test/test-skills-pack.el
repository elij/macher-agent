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

  (it "SKLP-02: discovers bundled skills without wire compact command"
    (let ((macher-agent-plugin-skill-directories nil)
          (macher-agent-skill-directories nil)
          (macher-agent-install-hook nil)
          (gptel--known-tools nil)
          (gptel--known-presets nil)
          (gptel-directives nil)
          (macher-agent-global-skills-alist nil)
          (macher-agent-tools-registry nil))
      (unwind-protect
          (progn
            (macher-agent-skills-install)
            (macher-agent-initialize-skills)
            (dolist (sym '(macher-agent-router
                           macher-agent-plan
                           macher-agent-synthesiser
                           macher-agent-worker
                           skill-creator
                           skill-converter
                           tool-creator
                           inkscape-multipage-presentation))
              (expect (assq sym macher-agent-global-skills-alist) :to-be-truthy))
            (expect (assq 'compact macher-agent-global-skills-alist) :to-be nil))
        (macher-agent-skills-uninstall)))))
;;; test-skills-pack.el ends here
