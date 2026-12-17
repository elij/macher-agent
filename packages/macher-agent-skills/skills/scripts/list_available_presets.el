;;; list_available_presets.el --- Read-only preset discovery tool -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)
(require 'gptel)
(require 'macher-agent-core)

(setq macher-agent-list-available-presets-tool
      (gptel-make-tool
       :name "list_available_presets"
       :description "List all active non-command presets/skills available across the current workspace, plugin packs, and user configuration, including each preset's description, exclusive flag, model override, and tool names. Use this before creating new JIT skills so you can compose existing domain presets instead of duplicating them."
       :category "metacognition"
       :include nil
       :args '((:name "filter"
                :type "string"
                :optional t
                :description "Optional case-insensitive substring filter matching preset name or description."))
       :function (lambda (&optional filter)
                   (funcall (get 'macher-agent-list-available-presets-tool 'ptc-function)
                            filter nil nil))))

(put 'macher-agent-list-available-presets-tool 'ptc-function
     (lambda (&optional filter context _root)
       (let* ((ctx-in-filter (and (null context) (macher-agent-valid-context-p filter)))
              (raw-filter (unless ctx-in-filter filter))
              (needle (when (and (stringp raw-filter)
                                 (not (string-empty-p (string-trim raw-filter))))
                        (downcase (string-trim raw-filter))))
              (ctx (or (if ctx-in-filter filter context)
                       (ignore-errors (macher-agent-resolve-context (current-buffer)))))
              (seen (make-hash-table :test 'eq))
              (rows nil))
         (cl-labels
             ((extract-tool-names (tools)
                (let ((names nil)
                      (dynamic-p nil))
                  (cl-labels
                      ((walk (item)
                         (cond
                          ((null item) nil)
                          ((and (fboundp 'gptel-tool-p) (gptel-tool-p item))
                           (let ((n (gptel-tool-name item)))
                             (when (and (stringp n) (not (member n names)))
                               (push n names))))
                          ((stringp item)
                           (unless (member item names)
                             (push item names)))
                          ((keywordp item)
                           (when (memq item '(:function :eval))
                             (setq dynamic-p t)))
                          ((functionp item)
                           (setq dynamic-p t))
                          ((symbolp item)
                           (let ((n (symbol-name item)))
                             (unless (member n names)
                               (push n names))))
                          ((vectorp item)
                           (mapc #'walk item))
                          ((consp item)
                           (cond
                            ((keywordp (car item))
                             (let ((tail item))
                               (while (consp tail)
                                 (let ((k (pop tail))
                                       (v (when (consp tail) (pop tail))))
                                   (cond
                                    ((memq k '(:function :eval))
                                     (setq dynamic-p t))
                                    ((memq k '(:append :prepend))
                                     (walk v))
                                    (t
                                     (walk v)))))))
                            (t
                             (mapc #'walk item)))))))
                    (walk tools))
                  (let ((res (nreverse names)))
                    (if (and (null res) dynamic-p)
                        (list "<dynamic>")
                      res))))
              (collect-alist (alist source)
                (dolist (entry alist)
                  (let* ((sym (car entry))
                         (spec (cdr entry)))
                    (when (and (symbolp sym)
                               (listp spec)
                               (not (gethash sym seen)))
                      (let* ((meta (get sym 'macher-agent-preset-meta))
                             (is-cmd (or (plist-get spec :is-command)
                                         (plist-get meta :is-command))))
                        (unless is-cmd
                          (puthash sym t seen)
                          (let* ((name (symbol-name sym))
                                 (desc (or (plist-get spec :description) ""))
                                 (desc-clean (replace-regexp-in-string "[ \t\n\r]+" " " (string-trim desc)))
                                 (excl (or (plist-get spec :exclusive)
                                           (plist-get meta :exclusive)))
                                 (model (plist-get spec :model))
                                 (tools (extract-tool-names (plist-get spec :tools))))
                            (when (or (null needle)
                                      (string-match-p (regexp-quote needle) (downcase name))
                                      (string-match-p (regexp-quote needle) (downcase desc-clean)))
                              (push (list :name name
                                          :source source
                                          :exclusive (if excl "yes" "no")
                                          :model (if model (format "%s" model) "inherit")
                                          :desc (if (> (length desc-clean) 120)
                                                    (concat (substring desc-clean 0 117) "...")
                                                  desc-clean)
                                          :tools (if tools (string-join tools ", ") "none"))
                                    rows))))))))))
           (when (macher-agent-valid-context-p ctx)
             (collect-alist (macher-agent-context-skills ctx) "workspace"))
           (collect-alist (bound-and-true-p macher-agent-global-skills-alist) "global")
           (collect-alist (bound-and-true-p gptel--known-presets) "preset")
           (setq rows (sort rows (lambda (a b) (string< (plist-get a :name) (plist-get b :name)))))
           (if (null rows)
               (if needle
                   (format "No presets matched filter '%s'." needle)
                 "No presets found.")
             (concat
              (format "Available presets (%d):\n" (length rows))
              (mapconcat
               (lambda (r)
                 (format "- %s [src=%s, exclusive=%s, model=%s] | desc: %s | tools: %s"
                         (plist-get r :name)
                         (plist-get r :source)
                         (plist-get r :exclusive)
                         (plist-get r :model)
                         (plist-get r :desc)
                         (plist-get r :tools)))
               rows "\n")))))))
