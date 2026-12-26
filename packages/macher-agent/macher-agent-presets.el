;;; macher-agent-presets.el --- Skill facade for directives -*- lexical-binding: t; -*-

;;; Commentary:
;; Skill facade for directives and presets in Macher Agent.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'org)
(require 'gptel)
(require 'macher-agent-core)

(declare-function set-gptel-tool-category "gptel" (tool category))
(declare-function gptel--copy-tool "gptel-request" (tool))
(declare-function gptel--setup-directive-menu "gptel-transient" (sym &optional prompt))
(declare-function gptel--parse-directive "gptel-request" (directive &optional raw))

(defvar gptel--preset)
(defvar gptel--known-presets)
(defvar gptel--known-tools)
(defvar gptel-directives)
(defvar gptel-system-prompt)
(defvar gptel-model)
(defvar gptel-backend)
(defvar gptel--known-backends)
(defvar gptel-temperature)
(defvar gptel-max-tokens)
(defvar gptel--request-params)
(defvar gptel-tools)
(defvar trusted-content)

(defcustom macher-agent-skill-directories nil
  "Specify user-defined directories to scan for skill definition files."
  :type '(repeat string)
  :group 'macher-agent)

(defcustom macher-agent-trusted-workspaces nil
  "List of workspace directory prefixes whose on-disk tool scripts are trusted.
Each entry is a directory path (abbreviated or absolute, for example
`\"~/my-workstation/\"').  On-disk tool scripts under a matching
directory — or under a matching directory or file entry in Emacs's
`trusted-content' (excluding `:all') — evaluate as trusted Emacs Lisp
while remaining scoped to that workspace's local tool registry.

Uncommitted VFS-staged edits to scripts inside a trusted workspace are
never treated as trusted and continue to run inside the sandboxed
evaluator until flushed to disk.

Marked risky so a repository's `.dir-locals.el' cannot silently grant
host execution trust."
  :type '(repeat directory)
  :risky t
  :group 'macher-agent)

(defvar macher-agent-plugin-skill-directories nil
  "List of skill directories registered by external plugin packages.")

(defvar macher-agent--active-tracked-files 'unbound
  "Pass-scoped cache of workspace tracked files during skill initialisation.")

(defvar macher-agent--active-ws-script-subdirs 'unbound
  "Pass-scoped cache of workspace skill subdirectories with `scripts/'.")

(defvar macher-agent--external-script-stats (make-hash-table :test #'equal)
  "Cache mapping external script paths to `(MTIME SIZE INODE)' for live reload.")

(defun macher-agent-register-skill-directory (dir)
  "Register plugin skills directory DIR for skill and tool discovery."
  (cl-check-type dir string)
  (let ((expanded (file-name-as-directory (expand-file-name dir))))
    (unless (member expanded macher-agent-plugin-skill-directories)
      (setq macher-agent-plugin-skill-directories
            (append macher-agent-plugin-skill-directories (list expanded))))
    expanded))

(defun macher-agent-unregister-skill-directory (dir)
  "Unregister plugin skills directory DIR from skill and tool discovery."
  (cl-check-type dir string)
  (let ((expanded (file-name-as-directory (expand-file-name dir))))
    (setq macher-agent-plugin-skill-directories
          (cl-remove-if (lambda (entry)
                          (and (stringp entry)
                               (string-equal (file-name-as-directory (expand-file-name entry))
                                             expanded)))
                        macher-agent-plugin-skill-directories))))

(defvar-local macher-agent-cached-boot-directive nil
  "Cached boot directive for `use_skill' restoration.")
(put 'macher-agent-cached-boot-directive 'permanent-local t)

(defvar-local macher-agent-cached-boot-directive-set nil
  "Flag indicating whether `macher-agent-cached-boot-directive' was saved.")
(put 'macher-agent-cached-boot-directive-set 'permanent-local t)

(defvar-local macher-agent-cached-presets-set nil
  "Flag indicating whether `macher-agent-cached-presets' was saved.")
(put 'macher-agent-cached-presets-set 'permanent-local t)

(defvar-local macher-agent-cached-skill-baseline nil
  "Baseline buffer settings plist saved prior to `use_skill' activation.")
(put 'macher-agent-cached-skill-baseline 'permanent-local t)

(defun macher-agent-has-cached-skill-state-p (&optional buf)
  "Return non-nil when BUF holds cached baseline state from `use_skill'."
  (let ((target (or buf (current-buffer))))
    (when (and (bufferp target) (buffer-live-p target))
      (or (buffer-local-value 'macher-agent-cached-presets-set target)
          (local-variable-p 'macher-agent-cached-presets target)
          (buffer-local-value 'macher-agent-cached-boot-directive-set target)
          (buffer-local-value 'macher-agent-cached-skill-baseline target)))))

(defvar macher-agent-mid-turn-recompile-function nil
  "Hook called with (TARGET-BUF &optional CONTEXT) to sync FSM mid-turn.")

(defvar macher-agent--workspace-tool-markers
  (make-hash-table :test 'eq :weakness 'key)
  "Weak-key set marking tool structs loaded from workspace script overrides.")

(defvar macher-agent-bundled-skills-dir
  (let ((base-file (or load-file-name
                       buffer-file-name
                       (locate-library "macher-agent-presets")
                       (locate-library "macher-agent"))))
    (expand-file-name "skills"
                      (if base-file
                          (file-name-directory base-file)
                        default-directory)))
  "Store directory path to bundled skills.")

(defun macher-agent-resolve-bundled-skills-dir ()
  "Return live bundled skills directory, relocating if cached path expired."
  (if (and (bound-and-true-p macher-agent-bundled-skills-dir)
           (file-directory-p macher-agent-bundled-skills-dir))
      macher-agent-bundled-skills-dir
    (when-let* ((lib (or (locate-library "macher-agent-presets")
                         (locate-library "macher-agent")))
                (dir (expand-file-name "skills" (file-name-directory lib)))
                ((file-directory-p dir)))
      (setq macher-agent-bundled-skills-dir dir))))

(defconst macher-agent--preset-meta-keys
  '(:exclusive :is-command :boot-directive :ptc-primitives :server-tools)
  "Preset keys managed by `macher-agent' outside `gptel--known-presets'.")

(defun macher-agent-set-preset-meta (sym &rest meta)
  "Attach `macher-agent' preset META plist to preset symbol SYM."
  (cl-check-type sym symbol)
  (put sym 'macher-agent-preset-meta meta)
  sym)

(defun macher-agent-merge-preset-meta (sym &rest specs)
  "Merge preset SPECS and symbol-property metadata for SYM into one plist."
  (let ((sym-meta (and (symbolp sym) (get sym 'macher-agent-preset-meta)))
        (result nil))
    (dolist (spec (append specs (list sym-meta)))
      (when (and (listp spec) (keywordp (car spec)))
        (let ((tail spec))
          (while (consp tail)
            (let ((k (pop tail))
                  (v (pop tail)))
              (unless (plist-member result k)
                (setq result (plist-put result k v))))))))
    result))

(defun macher-agent-copy-tool (tool)
  "Return a shallow copy of gptel TOOL struct."
  (if (fboundp 'gptel--copy-tool)
      (gptel--copy-tool tool)
    (copy-sequence tool)))

(defun macher-agent-map-known-tool-alists (fn)
  "Call FN with default and every buffer-local known-tools alist."
  (cl-check-type fn function)
  (when (default-boundp 'gptel--known-tools)
    (funcall fn (default-value 'gptel--known-tools)))
  (when (local-variable-p 'gptel--known-tools)
    (funcall fn gptel--known-tools))
  (dolist (buf (buffer-list))
    (when (and (buffer-live-p buf)
               (local-variable-p 'gptel--known-tools buf))
      (funcall fn (buffer-local-value 'gptel--known-tools buf)))))

(defun macher-agent-load-script-isolated (file)
  "Load Emacs Lisp tool script FILE without mutating global known tools."
  (cl-check-type file string)
  (let ((gptel--known-tools (and (boundp 'gptel--known-tools)
                                 (copy-tree gptel--known-tools))))
    (load file nil t)))

(defun macher-agent-local-tools-table (context)
  "Return persistent local tools table for CONTEXT, creating it if needed."
  (cl-check-type context macher-agent-context)
  (let ((table (macher-agent-context-tools context)))
    (if (hash-table-p table)
        table
      (let ((new-table (make-hash-table :test 'equal)))
        (setf (macher-agent-context-tools context) new-table)
        new-table))))

(defun macher-agent--parse-frontmatter-list-item (line)
  "Extract list item string from LINE when matching frontmatter syntax."
  (when (string-match "^[ \t]*-[ \t]+\"?\\([^\"]+\\)\"?" line)
    (string-trim (match-string 1 line))))

(defun macher-agent--parse-frontmatter-kv-pair (key raw-val ht)
  "Parse frontmatter KEY and non-empty RAW-VAL into hash table HT."
  (cl-check-type raw-val string)
  (cl-assert (not (string-empty-p raw-val)))
  (cond
   ((string-match "^\\[\\(.*\\)\\]$" raw-val)
    (let* ((inner (match-string 1 raw-val))
           (items (split-string inner "[, \t\n\r\"]+" t)))
      (puthash key items ht)
      nil))
   (t
    (let ((clean-val (replace-regexp-in-string "\\`['\"]\\|['\"]\\'" "" raw-val)))
      (cond
       ((member (downcase clean-val) '("true" "yes" "1")) (puthash key t ht))
       ((member (downcase clean-val) '("false" "no" "0")) (puthash key nil ht))
       (t (puthash key clean-val ht))))
    nil)))

(defun macher-agent--parse-frontmatter (text)
  "Parse a YAML frontmatter TEXT block into a hash table."
  (let ((ht (make-hash-table :test 'equal))
        (lines (split-string text "\n"))
        (current-list-key nil)
        (current-list-val nil))
    (dolist (line lines)
      (let ((item (and current-list-key (macher-agent--parse-frontmatter-list-item line))))
        (if item
            (push item current-list-val)
          (when (string-match "^\\([A-Za-z0-9_-]+\\):[ \t]*\\(.*\\)$" line)
            (when current-list-key
              (puthash current-list-key (nreverse current-list-val) ht)
              (setq current-list-key nil
                    current-list-val nil))
            (let* ((key (match-string 1 line))
                   (raw-val (string-trim (match-string 2 line))))
              (if (string-empty-p raw-val)
                  (setq current-list-key key
                        current-list-val nil)
                (macher-agent--parse-frontmatter-kv-pair key raw-val ht)))))))
    (when current-list-key
      (puthash current-list-key (nreverse current-list-val) ht))
    ht))

(defun macher-agent--resolve-skill-workspace-content (candidates context)
  "Resolve workspace storage content for CANDIDATES in CONTEXT."
  (cl-check-type context macher-agent-context)
  (when (functionp macher-agent-workspace-read-file-function)
    (or (cl-loop for cand in candidates
                 thereis (funcall macher-agent-workspace-read-file-function context cand t))
        (cl-loop for cand in candidates
                 thereis (funcall macher-agent-workspace-read-file-function context cand nil)))))

(defun macher-agent--normalize-server-tool-names (tools)
  "Normalise server-side TOOLS into a deduplicated list of non-empty strings."
  (let ((raw (if (vectorp tools) (append tools nil) (ensure-list tools)))
        (acc nil))
    (dolist (item raw (nreverse acc))
      (when (or (stringp item) (symbolp item))
        (let ((clean (string-trim (if (symbolp item) (symbol-name item) item))))
          (setq clean (replace-regexp-in-string "\\`:+" "" clean))
          (when (and (not (string-empty-p clean))
                     (not (member clean acc)))
            (push clean acc)))))))

(defun macher-agent--server-tools-request-params (server-tools &optional _backend)
  "Build API `:request-params' plist for SERVER-TOOLS names, or nil."
  (when-let* ((names (macher-agent--normalize-server-tool-names server-tools)))
    (list :tools
          (vconcat
           (mapcar (lambda (tname)
                     (list (intern (concat ":" tname)) nil))
                   names)))))

(defun macher-agent--extract-skill-frontmatter-and-body ()
  "Extract frontmatter metadata and body string from the current buffer."
  (goto-char (point-min))
  (let ((fm-hash (make-hash-table :test 'equal))
        body name has-tools)
    (when-let* ((_ (re-search-forward "^---\n" nil t))
                (start (point))
                (_ (re-search-forward "^---\n" nil t))
                (frontmatter (buffer-substring-no-properties start
                                                             (match-beginning 0))))
      (setq fm-hash (macher-agent--parse-frontmatter frontmatter)))
    (setq body (string-trim (buffer-substring-no-properties (point) (point-max))))
    (setq name (gethash "name" fm-hash))
    (setq has-tools (not (eq (gethash "allowed-tools" fm-hash 'missing) 'missing)))
    (let* ((allowed-tools (gethash "allowed-tools" fm-hash))
           (server-tools (macher-agent--normalize-server-tool-names
                          (gethash "server-tools" fm-hash))))
      (list :name name
            :name-sym (when name (intern name))
            :description (gethash "description" fm-hash)
            :model (gethash "model" fm-hash)
            :backend (gethash "backend" fm-hash)
            :boot-directive (gethash "boot-directive" fm-hash)
            :has-tools has-tools
            :allowed-tools allowed-tools
            :server-tools server-tools
            :exclusive (gethash "exclusive" fm-hash)
            :ptc-primitives (when-let* ((raw (gethash "ptc-primitives" fm-hash)))
                              (if (listp raw)
                                  (mapcar (lambda (p) (if (symbolp p) p (intern p))) raw)
                                raw))
            :system body))))

(defun macher-agent-parse-skill-file (filepath context)
  "Parse FILEPATH string strictly bound to CONTEXT struct."
  (cl-check-type filepath string)
  (cl-check-type context macher-agent-context)
  (let* ((workspace-root (macher-agent-context-project-root context))
         (abs-file (expand-file-name filepath))
         (rel-to-workspace (when (and workspace-root abs-file)
                             (file-relative-name abs-file workspace-root)))
         (visiting-buf (find-buffer-visiting abs-file))
         (visiting-buf-name (when visiting-buf (buffer-name visiting-buf)))
         (candidates (delq nil (list filepath abs-file rel-to-workspace visiting-buf-name)))
         (ws-content (macher-agent--resolve-skill-workspace-content candidates context)))
    (unless (or (file-exists-p filepath) ws-content)
      (error "Skill file not found on disk or in workspace storage: %s" filepath))
    (with-temp-buffer
      (let ((org-inhibit-startup t))
        (setq default-directory (file-name-directory abs-file))
        (if ws-content
            (insert ws-content)
          (insert-file-contents abs-file))
        (goto-char (point-min))
        (org-mode)
        (when (fboundp 'org-macro-initialize-templates)
          (org-macro-initialize-templates))
        (when (fboundp 'org-macro-replace-all)
          (let ((templates (bound-and-true-p org-macro-templates)))
            (when (boundp 'macher-agent-skill-macros)
              (setq templates (append macher-agent-skill-macros templates)))
            (org-macro-replace-all templates)))
        (setq-local buffer-file-name abs-file)
        (unwind-protect
            (macher-agent--extract-skill-frontmatter-and-body)
          (set-buffer-modified-p nil))))))

(defun macher-agent-secure-ast-p (form)
  "Verify list FORM contains no unsafe definitions."
  (cl-check-type form list)
  (cond
   ((null form) t)
   ((memq (car form) '(defun cl-defun defvar defcustom defmacro defalias fset eval advice-add setq-default)) nil)
   (t (and (if (listp (car form)) (macher-agent-secure-ast-p (car form)) t)
           (if (listp (cdr form)) (macher-agent-secure-ast-p (cdr form)) t)))))

(defun macher-agent--read-and-validate-form (buf &optional validation-cb)
  "Read a single form from BUF and optionally run VALIDATION-CB."
  (let ((form (read buf)))
    (when (and validation-cb (not (funcall validation-cb form)))
      (error "Validation failed for form: %S" form))
    form))

(defun macher-agent--parse-safe-forms (content &optional validation-cb)
  "Parse CONTENT into Lisp forms, checking each with VALIDATION-CB."
  (with-temp-buffer
    (insert content)
    (goto-char (point-min))
    (let ((forms nil))
      (condition-case nil
          (while t
            (push (macher-agent--read-and-validate-form (current-buffer) validation-cb) forms))
        (end-of-file nil))
      (nreverse forms))))

(defun macher-agent--parse-and-validate-tool-ast (content tool-name)
  "Parse CONTENT and validate its AST forms for TOOL-NAME."
  (condition-case err
      (macher-agent--parse-safe-forms content
                                      (lambda (f)
                                        (if (macher-agent-secure-ast-p f)
                                            t
                                          (message "Macher-Agent SECURITY WARNING: Skipped tool '%s' because it attempts to evaluate top-level definition: %s"
                                                   tool-name (car f))
                                          nil)))
    (error
     (message "Macher-Agent: Failed to parse tool %s - %s" tool-name err)
     nil)))

(defun macher-agent--eval-form-and-extract-tool (form)
  "Evaluate FORM and extract a valid tool structure if produced."
  (let ((res (eval form t)))
    (cond
     ((macher-agent-tool-valid-p res) res)
     ((and (symbolp res) (boundp res) (macher-agent-tool-valid-p (symbol-value res)))
      (symbol-value res))
     (t nil))))

(defun macher-agent-evaluate-trusted-tool-ast (forms tool-name &optional _workspace-override-p)
  "Evaluate trusted FORMS for TOOL-NAME and return the captured tool."
  (let ((captured-tool nil))
    (condition-case err
        (dolist (form forms)
          (when-let* ((tool (macher-agent--eval-form-and-extract-tool form)))
            (setq captured-tool tool)))
      (error
       (message "Macher-Agent: Failed to evaluate tool %s - %s" tool-name err)
       (setq captured-tool nil)))
    captured-tool))

(defvar macher-agent-evaluate-tool-forms-function nil
  "Sandboxed evaluator `(FORMS TOOL-NAME &optional WORKSPACE-OVERRIDE-P)'.
Installed by `macher-agent-sandbox' to evaluate workspace-local tool
scripts inside the PTC sandbox.  When nil, workspace-local tool scripts
are refused.")

(defun macher-agent--read-first-existing-file (paths)
  "Read content string from the first existing file path in PATHS."
  (catch 'found
    (dolist (path paths)
      (when (and path (file-exists-p path))
        (with-temp-buffer
          (insert-file-contents path)
          (throw 'found (buffer-string)))))
    nil))

(defun macher-agent--read-workspace-or-disk (context path)
  "Read content for PATH from CONTEXT workspace or disk, or nil if absent."
  (let* ((ws-root (when (macher-agent-valid-context-p context)
                    (or (macher-agent-context-project-root context)
                        (macher-agent-context-workspace-root context))))
         (in-ws (and ws-root path
                     (or (not (file-name-absolute-p path))
                         (let ((canon-ws (file-name-as-directory
                                          (file-truename (expand-file-name ws-root))))
                               (canon-path (file-truename (expand-file-name path))))
                           (string-prefix-p canon-ws canon-path))))))
    (if (and in-ws (functionp macher-agent-workspace-read-file-function) context path)
        (funcall macher-agent-workspace-read-file-function context path)
      (let ((disk-path (if (and path ws-root (not (file-name-absolute-p path)))
                           (expand-file-name path ws-root)
                         path)))
        (when (and disk-path (file-exists-p disk-path) (not (file-directory-p disk-path)))
          (ignore-errors
            (with-temp-buffer
              (insert-file-contents disk-path)
              (buffer-string))))))))

(defun macher-agent--skill-name-from-path (path)
  "Extract skill or command symbol from PATH for deletion."
  (when (stringp path)
    (let ((nondir (file-name-nondirectory path)))
      (cond
       ((string-equal nondir "SKILL.md")
        (let ((parent-dir (file-name-nondirectory (directory-file-name (file-name-directory path)))))
          (unless (string-empty-p parent-dir)
            (intern parent-dir))))
       ((and (string-match-p "\\(?:\\`\\|/\\)commands/" path)
             (string-match-p "\\.md\\'" path))
        (intern (file-name-sans-extension nondir)))
       ((and (string-match-p "\\(?:\\`\\|/\\)\\.?skills/" path)
             (string-match-p "\\.md\\'" path))
        (intern (file-name-sans-extension nondir)))
       (t nil)))))

(defun macher-agent-managed-path-p (path)
  "Verify PATH against managed skill, command, or script signatures."
  (and (stringp path)
       (or (string-match-p "SKILL\\.md$" path)
           (string-match-p "\\(?:\\`\\|/\\)skills/" path)
           (string-match-p "\\(?:\\`\\|/\\)\\.skills/" path)
           (string-match-p "\\(?:\\`\\|/\\)commands/" path)
           (string-match-p "\\(?:\\`\\|/\\)scripts/\\([^/]+\\)\\.el\\'" path))))

(defun macher-agent--context-workspace-root (context)
  "Return canonical workspace root directory for valid CONTEXT, or nil."
  (when (macher-agent-valid-context-p context)
    (when-let* ((raw (or (macher-agent-context-project-root context)
                         (macher-agent-context-workspace-root context))))
      (file-name-as-directory (file-truename (expand-file-name raw))))))

(defun macher-agent--path-in-workspace-p (path ws-root)
  "Return non-nil when PATH lies inside WS-ROOT."
  (when (and (stringp path) (stringp ws-root))
    (if (not (file-name-absolute-p path))
        t
      (let ((canon-ws (file-name-as-directory
                       (file-truename (expand-file-name ws-root))))
            (canon-path (file-truename (expand-file-name path))))
        (or (string-prefix-p canon-ws canon-path)
            (string-equal (directory-file-name canon-ws)
                          (directory-file-name canon-path)))))))

(defun macher-agent--tool-name-variants (tool-name)
  "Return deduplicated list of string name variants for TOOL-NAME."
  (when-let* ((canon (macher-agent-canonical-tool-name tool-name)))
    (let ((under (replace-regexp-in-string "-" "_" canon))
          (hyphen (replace-regexp-in-string "_" "-" canon)))
      (delete-dups (list canon under hyphen)))))

(defun macher-agent--lookup-tool-in-table (variants table)
  "Return first valid tool matching any key in VARIANTS from TABLE."
  (when (hash-table-p table)
    (cl-loop for key in variants
             for val = (or (gethash key table)
                           (gethash (intern key) table))
             when (macher-agent-tool-valid-p val)
             return val)))

(defun macher-agent--context-live-buffers (context)
  "Return live buffers for CONTEXT, or compatible `current-buffer' if none."
  (let ((bufs nil)
        (owner (macher-agent-context-owner-buffer context))
        (origin (macher-agent-context-origin-buffer context)))
    (dolist (b (list owner origin))
      (when (and (bufferp b) (buffer-live-p b))
        (cl-pushnew b bufs :test #'eq)))
    (dolist (b (buffer-list))
      (when (and (buffer-live-p b)
                 (eq (buffer-local-value 'macher-agent-persistent-context b) context))
        (cl-pushnew b bufs :test #'eq)))
    (let ((cur (current-buffer)))
      (when (and (buffer-live-p cur)
                 (or (and (local-variable-p 'macher-agent-persistent-context cur)
                          (eq (buffer-local-value 'macher-agent-persistent-context cur) context))
                     (and (null bufs)
                          (or (not (local-variable-p 'macher-agent-persistent-context cur))
                              (null (buffer-local-value 'macher-agent-persistent-context cur))))))
        (cl-pushnew cur bufs :test #'eq)))
    (nreverse bufs)))

(defun macher-agent--unregister-tool-from-gptel-tables (variants)
  "Remove tools matching VARIANTS from buffer-local `gptel--known-tools'."
  (when (boundp 'gptel--known-tools)
    (setq-local gptel--known-tools
                (mapcar (lambda (cat-entry)
                          (if (consp (cdr cat-entry))
                              (cons (car cat-entry)
                                    (cl-remove-if (lambda (tool-entry)
                                                    (member (car-safe tool-entry) variants))
                                                  (cdr cat-entry)))
                            cat-entry))
                        gptel--known-tools))))

(defun macher-agent--get-tracked-workspace-files (context)
  "Return workspace-tracked files for CONTEXT, reusing pass-scoped cache."
  (if (not (eq macher-agent--active-tracked-files 'unbound))
      macher-agent--active-tracked-files
    (and (functionp macher-agent-workspace-list-files-function)
         (funcall macher-agent-workspace-list-files-function context))))

(defun macher-agent--get-ws-script-subdirs (ws-root)
  "Return sorted immediate subdirs of `skills/' and `.skills/' under WS-ROOT."
  (if (not (eq macher-agent--active-ws-script-subdirs 'unbound))
      macher-agent--active-ws-script-subdirs
    (let ((dirs nil))
      (dolist (sub-name '("skills" ".skills"))
        (let ((base (expand-file-name sub-name ws-root)))
          (when (file-directory-p base)
            (dolist (sub (sort (directory-files base t macher-agent--file-scan-regex) #'string<))
              (when (and (file-directory-p sub)
                         (file-directory-p (expand-file-name "scripts" sub)))
                (push sub dirs))))))
      (nreverse dirs))))

(defun macher-agent--collect-workspace-script-candidates (variants context &optional dir-context)
  "Collect workspace script paths for VARIANTS in CONTEXT and DIR-CONTEXT."
  (when-let* ((ws-root (macher-agent--context-workspace-root context)))
    (let ((candidates nil)
          (tracked (macher-agent--get-tracked-workspace-files context)))
      (when (and dir-context (macher-agent--path-in-workspace-p dir-context ws-root))
        (let ((norm-dir (file-name-as-directory (file-truename (expand-file-name dir-context)))))
          (dolist (v variants)
            (push (expand-file-name (format "scripts/%s.el" v) norm-dir) candidates))))
      (dolist (v variants)
        (push (expand-file-name (format "skills/scripts/%s.el" v) ws-root) candidates)
        (push (expand-file-name (format ".skills/scripts/%s.el" v) ws-root) candidates))
      (when tracked
        (let ((ws-top nil)
              (ws-dot-top nil)
              (ws-nested nil)
              (ws-dot-nested nil)
              (ws-root-scripts nil))
          (dolist (rel tracked)
            (when (stringp rel)
              (dolist (v variants)
                (let ((fname (regexp-quote (format "%s.el" v))))
                  (cond
                   ((string-match-p (format "\\`skills/scripts/%s\\'" fname) rel)
                    (push (expand-file-name rel ws-root) ws-top))
                   ((string-match-p (format "\\`\\.skills/scripts/%s\\'" fname) rel)
                    (push (expand-file-name rel ws-root) ws-dot-top))
                   ((string-match-p (format "\\`skills/[^/]+/scripts/%s\\'" fname) rel)
                    (push (expand-file-name rel ws-root) ws-nested))
                   ((string-match-p (format "\\`\\.skills/[^/]+/scripts/%s\\'" fname) rel)
                    (push (expand-file-name rel ws-root) ws-dot-nested))
                   ((string-match-p (format "\\`scripts/%s\\'" fname) rel)
                    (push (expand-file-name rel ws-root) ws-root-scripts)))))))
          (dolist (group (list ws-top ws-dot-top ws-nested ws-dot-nested ws-root-scripts))
            (dolist (p (sort group #'string<))
              (push p candidates)))))
      (dolist (sub (macher-agent--get-ws-script-subdirs ws-root))
        (dolist (v variants)
          (push (expand-file-name (format "scripts/%s.el" v) sub) candidates)))
      (dolist (v variants)
        (push (expand-file-name (format "scripts/%s.el" v) ws-root) candidates))
      (delete-dups (nreverse candidates)))))

(defun macher-agent--collect-external-script-candidates (variants &optional dir-context)
  "Collect non-workspace script paths for VARIANTS and DIR-CONTEXT."
  (let ((candidates nil)
        (search-dirs (delq nil
                           (append
                            (when dir-context (list dir-context))
                            (when (boundp 'macher-agent-skill-directories)
                              macher-agent-skill-directories)
                            (when (boundp 'macher-agent-plugin-skill-directories)
                              macher-agent-plugin-skill-directories)
                            (when-let* ((bdir (macher-agent-resolve-bundled-skills-dir)))
                              (list bdir))))))
    (dolist (dir (delete-dups (mapcar #'expand-file-name search-dirs)))
      (dolist (v variants)
        (push (expand-file-name (format "scripts/%s.el" v) dir) candidates))
      (when (file-directory-p dir)
        (dolist (sub (sort (directory-files dir t macher-agent--file-scan-regex) #'string<))
          (when (file-directory-p sub)
            (dolist (v variants)
              (push (expand-file-name (format "scripts/%s.el" v) sub) candidates))))))
    (delete-dups (nreverse candidates))))

(defun macher-agent--prune-skill-from-buffers (sym buffers)
  "Remove preset metadata and local table entries for SYM across BUFFERS."
  (when (symbolp sym)
    (cl-remprop sym 'macher-agent-preset-meta)
    (dolist (buf buffers)
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (when (local-variable-p 'gptel--known-presets buf)
            (setq-local gptel--known-presets
                        (cl-remove sym gptel--known-presets :key #'car-safe :test #'eq)))
          (when (local-variable-p 'gptel-directives buf)
            (setq-local gptel-directives
                        (cl-remove sym gptel-directives :key #'car-safe :test #'eq))))))))

(defun macher-agent-mutation-dispatcher (&rest args)
  "Dispatch context mutation ARGS to workspace-local invalidation handlers."
  (let* ((path (cl-find-if #'stringp args))
         (context (or (cl-find-if #'macher-agent-valid-context-p args)
                      (macher-agent-resolve-context))))
    (when (and context (or (null path) (macher-agent-managed-path-p path)))
      (macher-agent-invalidate-skills-signature context)
      (let* ((ws-root (macher-agent--context-workspace-root context))
             (is-script (and path
                             (string-match "\\(?:\\`\\|/\\)scripts/\\([^/]+\\)\\.el\\'" path)))
             (script-tool-name (when is-script (match-string 1 path)))
             (script-exists (when is-script
                              (macher-agent--read-workspace-or-disk context path)))
             (target-bufs (macher-agent--context-live-buffers context)))
        (when is-script
          (let* ((variants (macher-agent--tool-name-variants script-tool-name))
                 (local-reg (macher-agent-local-tools-table context))
                 (abs-path (if (and ws-root (not (file-name-absolute-p path)))
                               (expand-file-name path ws-root)
                             (expand-file-name path)))
                 (script-dir-context
                  (directory-file-name
                   (file-name-directory
                    (directory-file-name (file-name-directory abs-path))))))
            (dolist (variant variants)
              (remhash variant local-reg)
              (remhash (intern variant) local-reg))
            (if script-exists
                (let ((reloaded (macher-agent-resolve-tool
                                 script-tool-name local-reg script-dir-context context)))
                  (when (macher-agent-tool-valid-p reloaded)
                    (let ((cat (or (gptel-tool-category reloaded) "macher-agent"))
                          (reloaded-name (gptel-tool-name reloaded)))
                      (dolist (buf target-bufs)
                        (when (buffer-live-p buf)
                          (with-current-buffer buf
                            (macher-agent--unregister-tool-from-gptel-tables
                             (delete-dups (cons reloaded-name variants)))
                            (macher-agent-register-tool-in-gptel-tables reloaded cat)
                            (when (and (local-variable-p 'gptel-tools buf)
                                       (listp gptel-tools))
                              (setq-local gptel-tools
                                          (mapcar (lambda (tl)
                                                    (if (and (macher-agent-tool-valid-p tl)
                                                             (member (gptel-tool-name tl)
                                                                     (cons reloaded-name variants)))
                                                        reloaded
                                                      tl))
                                                  gptel-tools)))))))))
              (let ((bufs-with-tool nil))
                (dolist (buf target-bufs)
                  (when (buffer-live-p buf)
                    (with-current-buffer buf
                      (macher-agent--unregister-tool-from-gptel-tables variants)
                      (when (and (local-variable-p 'gptel-tools buf)
                                 (listp gptel-tools))
                        (when (cl-some (lambda (tl)
                                         (and (macher-agent-tool-valid-p tl)
                                              (member (gptel-tool-name tl) variants)))
                                       gptel-tools)
                          (push buf bufs-with-tool))
                        (setq-local gptel-tools
                                    (cl-remove-if (lambda (tl)
                                                    (and (macher-agent-tool-valid-p tl)
                                                         (member (gptel-tool-name tl) variants)))
                                                  gptel-tools))))))
                (when-let* ((fallback (with-temp-buffer
                                        (macher-agent-resolve-tool
                                         script-tool-name nil nil context)))
                            ((macher-agent-tool-valid-p fallback)))
                  (let ((cat (or (gptel-tool-category fallback) "macher-agent"))
                        (fb-name (gptel-tool-name fallback)))
                    (dolist (buf target-bufs)
                      (when (buffer-live-p buf)
                        (with-current-buffer buf
                          (macher-agent-register-tool-in-gptel-tables fallback cat)
                          (when (and (memq buf bufs-with-tool)
                                     (local-variable-p 'gptel-tools buf)
                                     (listp gptel-tools)
                                     (not (cl-some (lambda (tl)
                                                     (and (macher-agent-tool-valid-p tl)
                                                          (equal (gptel-tool-name tl) fb-name)))
                                                   gptel-tools)))
                            (setq-local gptel-tools
                                        (append gptel-tools (list fallback)))))))))))))
        (when (and path (null (macher-agent--read-workspace-or-disk context path)))
          (when-let* ((sym (macher-agent--skill-name-from-path path)))
            (setf (macher-agent-context-skills context)
                  (assq-delete-all sym (macher-agent-context-skills context)))
            (macher-agent--prune-skill-from-buffers sym target-bufs)))
        (when (or (null path)
                  (string-match-p "\\(?:\\`\\|/\\)\\.?skills/" path)
                  (string-match-p "\\(?:\\`\\|/\\)commands/" path)
                  (string-match-p "SKILL\\.md$" path))
          (macher-agent-initialize-skills context))
        (when (functionp macher-agent-mid-turn-recompile-function)
          (dolist (buf target-bufs)
            (when (and (buffer-live-p buf)
                       (buffer-local-value 'macher-agent-active-fsm buf))
              (funcall macher-agent-mid-turn-recompile-function buf context))))))))

(defun macher-agent--path-in-dir-p (path dir)
  "Return non-nil when PATH resides inside directory DIR."
  (when (and (stringp path) (not (string-empty-p path))
             (stringp dir) (not (string-empty-p dir)))
    (let* ((exp-path (expand-file-name path))
           (canon-path (if (file-exists-p exp-path)
                           (file-truename exp-path)
                         exp-path))
           (exp-dir (expand-file-name dir))
           (canon-dir (file-name-as-directory
                       (if (file-exists-p exp-dir)
                           (file-truename exp-dir)
                         exp-dir))))
      (string-prefix-p canon-dir canon-path))))

(defun macher-agent--path-in-configured-ext-dir-p (path)
  "Return non-nil when PATH lies under a configured user, plugin, or bundled dir."
  (when (and (stringp path) (not (string-empty-p path)))
    (let ((dirs (delq nil
                      (append
                       (when (boundp 'macher-agent-skill-directories)
                         macher-agent-skill-directories)
                       (when (boundp 'macher-agent-plugin-skill-directories)
                         macher-agent-plugin-skill-directories)
                       (when-let* ((bdir (macher-agent-resolve-bundled-skills-dir)))
                         (list bdir))))))
      (cl-some (lambda (dir) (macher-agent--path-in-dir-p path dir)) dirs))))

(defun macher-agent--path-trusted-p (abs-path)
  "Return non-nil when on-disk ABS-PATH is explicitly trusted by the user.
Matches directory prefixes in `macher-agent-trusted-workspaces' and
directory or file entries in Emacs's `trusted-content' (excluding `:all')."
  (when (and (stringp abs-path) (not (string-empty-p abs-path)))
    (let* ((exp-path (expand-file-name abs-path))
           (canon-path (if (file-exists-p exp-path)
                           (file-truename exp-path)
                         exp-path)))
      (or (and (boundp 'macher-agent-trusted-workspaces)
               (listp macher-agent-trusted-workspaces)
               (cl-some (lambda (dir) (macher-agent--path-in-dir-p canon-path dir))
                        macher-agent-trusted-workspaces))
          (and (boundp 'trusted-content)
               (listp trusted-content)
               (cl-some
                (lambda (entry)
                  (when (and (stringp entry) (not (string-empty-p entry)))
                    (if (string-suffix-p "/" entry)
                        (macher-agent--path-in-dir-p canon-path entry)
                      (let* ((exp-entry (expand-file-name entry))
                             (canon-entry (if (file-exists-p exp-entry)
                                              (file-truename exp-entry)
                                            exp-entry)))
                        (string= canon-entry canon-path)))))
                trusted-content))))))

(defun macher-agent--locate-tool-source (tool-name context dir-context script-paths _workspace &optional workspace-only-p)
  "Locate source metadata plist for TOOL-NAME across SCRIPT-PATHS.
Searches workspace storage and disk using CONTEXT and DIR-CONTEXT,
returning `(:content STR :path ABS-PATH :vfs-staged BOOL)' or nil.
When WORKSPACE-ONLY-P is non-nil, restrict the lookup to paths inside
the workspace root of CONTEXT; when nil, exclude workspace paths unless
they reside under a configured skill directory."
  (let ((ws-root (macher-agent--context-workspace-root context)))
    (or (when script-paths
          (catch 'found
            (dolist (cand script-paths)
              (when (and cand
                         (or workspace-only-p
                             (not (and ws-root
                                       (macher-agent--path-in-workspace-p cand ws-root)))
                             (macher-agent--path-in-configured-ext-dir-p cand)))
                (let* ((staged (and (macher-agent-valid-context-p context)
                                    (functionp macher-agent-workspace-read-file-function)
                                    (funcall macher-agent-workspace-read-file-function
                                             context cand t)))
                       (content (or staged
                                    (if (macher-agent-valid-context-p context)
                                        (macher-agent--read-workspace-or-disk context cand)
                                      (macher-agent--read-first-existing-file (list cand))))))
                  (when content
                    (throw 'found (list :content content
                                        :path (expand-file-name cand)
                                        :vfs-staged (not (null staged))))))))
            nil))
        (when (and (macher-agent-valid-context-p context)
                   dir-context
                   (if workspace-only-p
                       (and ws-root
                            (macher-agent--path-in-workspace-p dir-context ws-root))
                     (or (not (and ws-root
                                   (macher-agent--path-in-workspace-p dir-context ws-root)))
                         (macher-agent--path-in-configured-ext-dir-p dir-context))))
          (let* ((script-path (expand-file-name (format "scripts/%s.el" tool-name) dir-context))
                 (workspace-root (macher-agent-context-workspace-root context))
                 (rel-to-workspace (when workspace-root
                                     (file-relative-name script-path workspace-root)))
                 (rel-to-dir (file-relative-name script-path dir-context))
                 (visiting-buf (find-buffer-visiting script-path))
                 (visiting-buf-name (when visiting-buf (buffer-name visiting-buf)))
                 (candidates (delq nil
                                   (list script-path rel-to-workspace
                                         rel-to-dir visiting-buf-name)))
                 (staged (when (functionp macher-agent-workspace-read-file-function)
                           (cl-loop for cand in candidates
                                    thereis (funcall macher-agent-workspace-read-file-function
                                                     context cand t))))
                 (content (or staged
                              (macher-agent--resolve-skill-workspace-content
                               candidates context))))
            (when content
              (list :content content
                    :path script-path
                    :vfs-staged (not (null staged)))))))))

(defun macher-agent--load-tool-from-source (canonical-name context dir-context script-paths workspace &optional workspace-override-p)
  "Load tool structure from source for CANONICAL-NAME.
Resolves source in CONTEXT, DIR-CONTEXT, SCRIPT-PATHS, and WORKSPACE.
When WORKSPACE-OVERRIDE-P is non-nil, clean on-disk scripts inside a
user-trusted workspace (`macher-agent-trusted-workspaces' or Emacs's
`trusted-content') evaluate as trusted Emacs Lisp; all other workspace
scripts (including uncommitted VFS-staged edits) require
`macher-agent-evaluate-tool-forms-function' to run inside the sandboxed
interpreter."
  (when canonical-name
    (when-let* ((source (macher-agent--locate-tool-source
                         canonical-name context dir-context script-paths workspace
                         workspace-override-p))
                (content (plist-get source :content)))
      (let* ((matched-path (plist-get source :path))
             (vfs-staged (plist-get source :vfs-staged))
             (trusted-ws-p (and workspace-override-p
                                (not vfs-staged)
                                (stringp matched-path)
                                (file-regular-p matched-path)
                                (macher-agent--path-trusted-p matched-path))))
        (if (and workspace-override-p (not trusted-ws-p))
            (if (not (functionp macher-agent-evaluate-tool-forms-function))
                (progn
                  (message "Macher-Agent SECURITY WARNING: Refused workspace tool '%s' because no sandboxed evaluator is installed."
                           canonical-name)
                  nil)
              (when-let* ((forms (condition-case err
                                     (macher-agent--parse-safe-forms content)
                                   (error
                                    (message "Macher-Agent: Failed to parse workspace tool %s - %s"
                                             canonical-name err)
                                    nil))))
                (let* ((gptel--known-tools (and (boundp 'gptel--known-tools)
                                                (copy-tree gptel--known-tools)))
                       (tool (funcall macher-agent-evaluate-tool-forms-function
                                      forms canonical-name t)))
                  (when (macher-agent-tool-valid-p tool)
                    (puthash tool t macher-agent--workspace-tool-markers))
                  tool)))
          (when-let* ((forms (macher-agent--parse-and-validate-tool-ast content canonical-name)))
            (let* ((ws-root (macher-agent--context-workspace-root context))
                   (bdir (macher-agent-resolve-bundled-skills-dir))
                   (isolate-gptel (or ws-root
                                      (and dir-context
                                           (not (and bdir (macher-agent--path-in-workspace-p dir-context bdir))))))
                   (gptel--known-tools (if isolate-gptel
                                           (and (boundp 'gptel--known-tools)
                                                (copy-tree gptel--known-tools))
                                         (bound-and-true-p gptel--known-tools)))
                   (tool (macher-agent-evaluate-trusted-tool-ast forms canonical-name nil)))
              (when (and workspace-override-p (macher-agent-tool-valid-p tool))
                (puthash tool t macher-agent--workspace-tool-markers))
              tool)))))))

(defun macher-agent--resolve-fallback-tool (tool-sym canonical-name)
  "Resolve TOOL-SYM or CANONICAL-NAME from loaded variables or gptel tables."
  (cl-check-type tool-sym symbol)
  (let* ((hyphen-name (replace-regexp-in-string "_" "-" (symbol-name tool-sym)))
         (tool-var (intern-soft (format "macher-agent-%s-tool" hyphen-name)))
         (sym-val (cond
                   ((and (boundp tool-sym) (macher-agent-tool-valid-p (symbol-value tool-sym)))
                    (symbol-value tool-sym))
                   ((and tool-var (boundp tool-var) (macher-agent-tool-valid-p (symbol-value tool-var)))
                    (symbol-value tool-var))
                   (t nil))))
    (or sym-val
        (when (fboundp 'gptel-get-tool)
          (or (ignore-errors (gptel-get-tool tool-sym))
              (when canonical-name
                (ignore-errors (gptel-get-tool canonical-name))))))))

(defun macher-agent--cache-tool (tool registry)
  "Cache validated TOOL struct into REGISTRY."
  (cl-check-type tool gptel-tool)
  (when (hash-table-p registry)
    (let ((canonical-name (macher-agent-canonical-tool-name tool)))
      (puthash canonical-name tool registry))))

(defun macher-agent-resolve-tool (tool-name tools-registry &optional dir-context context)
  "Resolve tool for TOOL-NAME using TOOLS-REGISTRY, DIR-CONTEXT, and CONTEXT.
Caches resolved tools in the workspace-local registry."
  (cl-check-type tool-name string)
  (let* ((valid-ctx (macher-agent-valid-context-p context))
         (local-reg (when valid-ctx
                      (macher-agent-local-tools-table context)))
         (ws-root (macher-agent--context-workspace-root context))
         (variants (macher-agent--tool-name-variants tool-name))
         (canonical-name (car variants))
         (dir-is-ws-p (and ws-root dir-context
                           (macher-agent--path-in-workspace-p dir-context ws-root)
                           (not (macher-agent--path-in-configured-ext-dir-p dir-context))))
         (workspace (when valid-ctx (macher-agent-context-workspace context)))
         (ws-cached
          (and canonical-name
               (or (when (and (hash-table-p local-reg)
                              (not (eq local-reg macher-agent-tools-registry)))
                     (macher-agent--lookup-tool-in-table variants local-reg))
                   (when (and (hash-table-p tools-registry)
                              (not (eq tools-registry macher-agent-tools-registry)))
                     (macher-agent--lookup-tool-in-table variants tools-registry))))))
    (or ws-cached
        (let* ((ws-script-paths
                (when (and canonical-name ws-root)
                  (macher-agent--collect-workspace-script-candidates
                   variants context dir-context)))
               (ws-loaded
                (when ws-script-paths
                  (macher-agent--load-tool-from-source
                   canonical-name context dir-context ws-script-paths workspace t))))
          (when (macher-agent-tool-valid-p ws-loaded)
            (if (hash-table-p local-reg)
                (macher-agent--cache-tool ws-loaded local-reg)
              (when (and (hash-table-p tools-registry)
                         (not (eq tools-registry macher-agent-tools-registry)))
                (macher-agent--cache-tool ws-loaded tools-registry)))
            ws-loaded))
        (and canonical-name
             (or (when (hash-table-p tools-registry)
                   (macher-agent--lookup-tool-in-table variants tools-registry))
                 (when (hash-table-p macher-agent-tools-registry)
                   (macher-agent--lookup-tool-in-table variants macher-agent-tools-registry))))
        (let* ((ext-dir (unless dir-is-ws-p dir-context))
               (ext-script-paths
                (when canonical-name
                  (macher-agent--collect-external-script-candidates variants ext-dir)))
               (loaded-tool
                (or (when ext-script-paths
                      (macher-agent--load-tool-from-source
                       canonical-name context ext-dir ext-script-paths workspace))
                    (macher-agent--resolve-fallback-tool (intern tool-name) canonical-name))))
          (when (macher-agent-tool-valid-p loaded-tool)
            (cond
             ((hash-table-p local-reg)
              (macher-agent--cache-tool loaded-tool local-reg))
             ((hash-table-p tools-registry)
              (macher-agent--cache-tool loaded-tool tools-registry))
             ((null dir-is-ws-p)
              (macher-agent--cache-tool loaded-tool macher-agent-tools-registry))))
          (or loaded-tool tool-name)))))

(defun macher-agent--load-script-files (script-files in-ws registry context)
  "Resolve and register SCRIPT-FILES into REGISTRY and CONTEXT.
When IN-WS is non-nil, read and refresh workspace overrides."
  (dolist (script (delete-dups (mapcar (lambda (s) (file-truename (expand-file-name s))) script-files)))
    (when (or (not in-ws)
              (macher-agent--read-workspace-or-disk context script))
      (let* ((base-name (file-name-base script))
             (script-parent-dir
              (directory-file-name
               (file-name-directory
                (directory-file-name (file-name-directory script))))))
        (if (and in-ws (not (eq registry macher-agent-tools-registry)))
            (dolist (v (macher-agent--tool-name-variants base-name))
              (remhash v registry)
              (remhash (intern v) registry))
          (when-let* ((attrs (file-attributes script 'integer))
                      (cur-stat (list (file-attribute-modification-time attrs)
                                      (file-attribute-size attrs)
                                      (file-attribute-inode-number attrs))))
            (let ((prev-stat (gethash script macher-agent--external-script-stats)))
              (when (and prev-stat (not (equal prev-stat cur-stat)))
                (dolist (v (macher-agent--tool-name-variants base-name))
                  (when (hash-table-p registry)
                    (remhash v registry)
                    (remhash (intern v) registry))
                  (when (hash-table-p macher-agent-tools-registry)
                    (remhash v macher-agent-tools-registry)
                    (remhash (intern v) macher-agent-tools-registry))))
              (puthash script cur-stat macher-agent--external-script-stats))))
        (when-let* ((tool (macher-agent-resolve-tool base-name registry script-parent-dir context))
                    ((macher-agent-tool-valid-p tool)))
          (macher-agent-register-tool-in-gptel-tables
           tool (or (gptel-tool-category tool) "macher-agent")))))))

(defun macher-agent--load-scripts-from-dir (skills-dir context)
  "Load script tools from SKILLS-DIR (`scripts/' and `*/scripts/') into CONTEXT."
  (cl-check-type skills-dir string)
  (cl-check-type context macher-agent-context)
  (let* ((expanded-dir (file-name-as-directory (file-truename (expand-file-name skills-dir))))
         (scripts-dir (expand-file-name "scripts" expanded-dir))
         (registry (macher-agent-local-tools-table context))
         (ws-root (macher-agent--context-workspace-root context))
         (in-ws (and ws-root (macher-agent--path-in-workspace-p expanded-dir ws-root)))
         (script-files (when (file-directory-p scripts-dir)
                         (directory-files scripts-dir t "\\.el\\'"))))
    (when (file-directory-p expanded-dir)
      (dolist (sub (directory-files expanded-dir t macher-agent--file-scan-regex))
        (when (file-directory-p sub)
          (let ((sub-scripts (expand-file-name "scripts" sub)))
            (when (file-directory-p sub-scripts)
              (setq script-files
                    (append script-files (directory-files sub-scripts t "\\.el\\'"))))))))
    (when-let* ((tracked (macher-agent--get-tracked-workspace-files context))
                (ws-root ws-root))
      (dolist (path tracked)
        (when-let* (((stringp path))
                    (abs-path (file-truename (expand-file-name path ws-root)))
                    ((string-prefix-p expanded-dir abs-path))
                    (rel (file-relative-name abs-path expanded-dir))
                    ((string-match-p "\\`\\(?:[^/]+/\\)?scripts/[^/]+\\.el\\'" rel)))
          (push abs-path script-files))))
    (macher-agent--load-script-files script-files in-ws registry context)))

(defun macher-agent-register-tool-in-gptel-tables (tool category)
  "Register TOOL struct into buffer-local `gptel--known-tools' under CATEGORY."
  (cl-check-type category string)
  (when (and (fboundp 'gptel-tool-p) (gptel-tool-p tool))
    (unless (local-variable-p 'gptel--known-tools)
      (setq-local gptel--known-tools (copy-tree (bound-and-true-p gptel--known-tools))))
    (let* ((cat-name (if (string-empty-p category) "macher-agent" category))
           (tool-name (gptel-tool-name tool)))
      (when (fboundp 'set-gptel-tool-category)
        (unless (gptel-tool-category tool)
          (set-gptel-tool-category tool cat-name)))
      (setf (alist-get tool-name
                       (alist-get cat-name gptel--known-tools nil nil #'equal)
                       nil nil #'equal)
            tool))))

(defun macher-agent--find-model-in-backend (backend model-str)
  "Search BACKEND for a model matching MODEL-STR."
  (when (and backend model-str (fboundp 'gptel-backend-p) (gptel-backend-p backend))
    (let ((target (if (symbolp model-str) (symbol-name model-str) (format "%s" model-str)))
          (models (gptel-backend-models backend))
          result)
      (dolist (m models)
        (unless result
          (let* ((m-raw (if (consp m) (car m) m))
                 (m-str (if (symbolp m-raw) (symbol-name m-raw) (format "%s" m-raw))))
            (when (equal m-str target)
              (setq result (cons backend m-raw))))))
      result)))

(defun macher-agent-resolve-backend-and-model (model-name)
  "Find first backend and model format matching MODEL-NAME."
  (when (and model-name (boundp 'gptel--known-backends))
    (let ((model-str (if (symbolp model-name) (symbol-name model-name) (format "%s" model-name)))
          result)
      (dolist (item gptel--known-backends)
        (unless result
          (setq result (macher-agent--find-model-in-backend (cdr item) model-str))))
      result)))

(defun macher-agent--resolve-backend (backend-spec)
  "Resolve BACKEND-SPEC to a valid `gptel-backend' struct, or nil.
Matches registered `gptel--known-backends' names exactly first, then
case-insensitively."
  (cond
   ((null backend-spec) nil)
   ((and (fboundp 'gptel-backend-p) (gptel-backend-p backend-spec))
    backend-spec)
   ((and (or (stringp backend-spec)
             (and (symbolp backend-spec) (not (eq backend-spec t))))
         (boundp 'gptel--known-backends))
    (let ((name (string-trim (if (symbolp backend-spec)
                                 (symbol-name backend-spec)
                               backend-spec))))
      (unless (string-empty-p name)
        (or (alist-get name gptel--known-backends nil nil #'equal)
            (cdr (cl-find-if
                  (lambda (entry)
                    (and (stringp (car entry))
                         (string-equal-ignore-case (car entry) name)))
                  gptel--known-backends))))))
   (t nil)))

(defun macher-agent--resolve-backend-or-model (backend-spec)
  "Resolve BACKEND-SPEC as a known backend or a misfiled model name.
Returns `(:backend BACKEND :inferred-model MODEL)' when BACKEND-SPEC
matches a registered backend (with nil `:inferred-model') or a model
registered on a known backend, or nil when unresolvable."
  (when backend-spec
    (if-let* ((backend (macher-agent--resolve-backend backend-spec)))
        (list :backend backend :inferred-model nil)
      (when (or (stringp backend-spec)
                (and (symbolp backend-spec) (not (eq backend-spec t))))
        (when-let* ((found (macher-agent-resolve-backend-and-model backend-spec)))
          (list :backend (car found) :inferred-model (cdr found)))))))

(defun macher-agent-resolve-model-and-backend (cur-backend cur-model new-backend-spec new-model-spec)
  "Resolve `(backend . model)' from buffer and spec parameters.
Uses CUR-BACKEND and CUR-MODEL as baseline, applying NEW-BACKEND-SPEC
and NEW-MODEL-SPEC when present.  If NEW-BACKEND-SPEC names a known
model instead of a backend, recovers its owning backend and promotes
the model when NEW-MODEL-SPEC is absent."
  (let* ((resolved-cur-backend (macher-agent--resolve-backend cur-backend))
         (backend-info (macher-agent--resolve-backend-or-model new-backend-spec))
         (explicit-backend (when (and backend-info (null (plist-get backend-info :inferred-model)))
                             (plist-get backend-info :backend)))
         (inferred-model (plist-get backend-info :inferred-model))
         (effective-model-spec (or new-model-spec inferred-model)))
    (cond
     (explicit-backend
      (let* ((resolved-model
              (cond
               (effective-model-spec
                (let ((match (macher-agent--find-model-in-backend explicit-backend effective-model-spec)))
                  (if (and match (not (symbolp effective-model-spec)))
                      (cdr match)
                    effective-model-spec)))
               ((and (gptel-backend-models explicit-backend)
                     (or (null cur-model)
                         (not (macher-agent--find-model-in-backend explicit-backend cur-model))))
                (let ((first-m (car (gptel-backend-models explicit-backend))))
                  (if (consp first-m) (car first-m) first-m)))
               (t cur-model))))
        (cons explicit-backend resolved-model)))
     (effective-model-spec
      (let* ((cur-supports (and resolved-cur-backend
                                (macher-agent--find-model-in-backend resolved-cur-backend effective-model-spec)))
             (found (unless cur-supports
                      (macher-agent-resolve-backend-and-model effective-model-spec)))
             (resolved-backend (or (car found) resolved-cur-backend cur-backend))
             (resolved-model (if (symbolp effective-model-spec)
                                 effective-model-spec
                               (or (cdr cur-supports) (cdr found) effective-model-spec))))
        (cons resolved-backend resolved-model)))
     (t
      (cons (or resolved-cur-backend cur-backend) cur-model)))))

(defun macher-agent--sync-gptel-known-presets (skills-alist)
  "Publish SKILLS-ALIST into buffer-local `gptel--known-presets'.
Also registers resolved tools in `gptel--known-tools'."
  (cl-check-type skills-alist list)
  (unless (local-variable-p 'gptel--known-presets)
    (setq-local gptel--known-presets
                (copy-alist (bound-and-true-p gptel--known-presets))))
  (unless (local-variable-p 'gptel-directives)
    (setq-local gptel-directives
                (copy-alist (bound-and-true-p gptel-directives))))
  (dolist (entry skills-alist)
    (let* ((sym (car entry))
           (spec (cdr entry))
           (tools (plist-get spec :tools))
           (resolved-tools
            (cl-loop for item in (ensure-list tools)
                     for tool = (cond
                                 ((and (fboundp 'gptel-tool-p) (gptel-tool-p item)) item)
                                 ((stringp item) (or (ignore-errors (gptel-get-tool item)) item))
                                 ((symbolp item) (or (ignore-errors (gptel-get-tool (symbol-name item))) item))
                                 (t item))
                     when tool collect tool)))
      (dolist (tool resolved-tools)
        (when (and (fboundp 'gptel-tool-p) (gptel-tool-p tool))
          (macher-agent-register-tool-in-gptel-tables tool (or (gptel-tool-category tool) "macher-agent"))))
      (let* ((sys-text (plist-get spec :system))
             (is-cmd (plist-get spec :is-command))
             (meta-plist nil))
        (dolist (k macher-agent--preset-meta-keys)
          (when (plist-member spec k)
            (when-let* ((val (plist-get spec k)))
              (setq meta-plist (plist-put meta-plist k val)))))
        (when (symbolp sym)
          (if meta-plist
              (put sym 'macher-agent-preset-meta meta-plist)
            (when (or (cl-some (lambda (k) (plist-member spec k))
                               macher-agent--preset-meta-keys)
                      (null (get sym 'macher-agent-preset-meta)))
              (cl-remprop sym 'macher-agent-preset-meta))))
        (unless is-cmd
          (let ((preset-plist (list :system sys-text)))
            (when-let* ((desc (plist-get spec :description)))
              (setq preset-plist (plist-put preset-plist :description desc)))
            (let* ((explicit-mod (plist-get spec :model))
                   (raw-backend (plist-get spec :backend))
                   (backend-info (when raw-backend
                                   (macher-agent--resolve-backend-or-model raw-backend)))
                   (resolved-backend (plist-get backend-info :backend))
                   (effective-mod (or explicit-mod (plist-get backend-info :inferred-model))))
              (when effective-mod
                (setq preset-plist (plist-put preset-plist :model effective-mod)))
              (when-let* ((req-params (plist-get spec :request-params)))
                (setq preset-plist (plist-put preset-plist :request-params req-params)))
              (when resolved-backend
                (let ((bname (and (fboundp 'gptel-backend-name)
                                  (gptel-backend-name resolved-backend))))
                  (setq preset-plist
                        (plist-put preset-plist :backend
                                   (if (and bname
                                            (boundp 'gptel--known-backends)
                                            (eq (alist-get bname gptel--known-backends nil nil #'equal)
                                                resolved-backend))
                                       bname
                                     resolved-backend))))))
            (let ((tool-names
                   (cl-loop for tool in resolved-tools
                            for tname = (cond
                                         ((and (fboundp 'gptel-tool-p) (gptel-tool-p tool))
                                          (gptel-tool-name tool))
                                         ((and (stringp tool)
                                               (fboundp 'gptel-get-tool)
                                               (ignore-errors (gptel-get-tool tool)))
                                          tool)
                                         (t nil))
                            when (and tname (not (member tname acc)))
                            collect tname into acc
                            finally return acc)))
              (cond
               (tool-names
                (setq preset-plist (plist-put preset-plist :tools tool-names)))
               ((or (plist-get spec :exclusive)
                    (plist-get spec :has-tools))
                (setq preset-plist (plist-put preset-plist :tools nil)))))
            (setf (alist-get sym gptel--known-presets) preset-plist)
            (when sys-text
              (setf (alist-get sym gptel-directives) sys-text)))))))
  (when (fboundp 'gptel--setup-directive-menu)
    (gptel--setup-directive-menu 'gptel-system-prompt "Agent Profile")))

(defun macher-agent--register-parsed-skill (parsed skill-file context)
  "Register PARSED skill metadata from SKILL-FILE directly into CONTEXT."
  (cl-check-type parsed list)
  (cl-check-type skill-file string)
  (cl-check-type context macher-agent-context)
  (when (or (string-match-p "\\(?:\\`\\|/\\)commands/" skill-file)
            (string-match-p "/commands/" (expand-file-name skill-file)))
    (setq parsed (plist-put parsed :is-command t)))
  (let ((sym (plist-get parsed :name-sym))
        (body (plist-get parsed :system)))
    (when (and sym body)
      (let* ((desc (plist-get parsed :description))
             (model (plist-get parsed :model))
             (backend (plist-get parsed :backend))
             (boot-directive (plist-get parsed :boot-directive))
             (tool-names (plist-get parsed :allowed-tools))
             (exclusive (plist-get parsed :exclusive))
             (server-tools (macher-agent--normalize-server-tool-names
                            (plist-get parsed :server-tools)))
             (request-params (plist-get parsed :request-params))
             (ptc-primitives (plist-get parsed :ptc-primitives))
             (has-tools (plist-get parsed :has-tools))
             (is-command (plist-get parsed :is-command))
             (skill-base-dir (file-name-directory skill-file))
             (registry (macher-agent-local-tools-table context))
             (resolved-local-tools
              (when tool-names
                (delq nil (mapcar (lambda (tname)
                                    (macher-agent-resolve-tool tname registry skill-base-dir context))
                                  tool-names))))
             (resolved-server-tools
              (when (and server-tools (functionp macher-agent-resolve-server-tool-function))
                (delq nil (mapcar (lambda (tname)
                                    (let ((tl (funcall macher-agent-resolve-server-tool-function
                                                       tname nil nil registry)))
                                      (when (macher-agent-tool-valid-p tl)
                                        (macher-agent-register-tool-in-gptel-tables
                                         tl (or (gptel-tool-category tl) "server"))
                                        tl)))
                                  server-tools))))
             (resolved-tools
              (let ((seen (make-hash-table :test 'equal))
                    (acc nil))
                (dolist (tl (append resolved-local-tools resolved-server-tools) (nreverse acc))
                  (let ((cname (macher-agent-canonical-tool-name tl)))
                    (unless (gethash cname seen)
                      (puthash cname t seen)
                      (push tl acc))))))
             (skill-plist
              (list :system body
                    :description desc
                    :model (when model (intern model))
                    :backend backend
                    :boot-directive boot-directive
                    :has-tools has-tools
                    :tools resolved-tools
                    :exclusive exclusive
                    :ptc-primitives ptc-primitives
                    :is-command is-command))
             (alist (macher-agent-context-skills context)))
        (when server-tools
          (setq skill-plist (plist-put skill-plist :server-tools server-tools)))
        (when request-params
          (setq skill-plist (plist-put skill-plist :request-params request-params)))
        (setf (alist-get sym alist) skill-plist)
        (setf (macher-agent-context-skills context) alist)))))

(defun macher-agent--load-skill-from-path (path context)
  "Load a skill definition from PATH into CONTEXT and register its metadata."
  (cl-check-type path string)
  (cl-check-type context macher-agent-context)
  (let* ((in-ws-storage (and (functionp macher-agent-workspace-read-file-function)
                             (funcall macher-agent-workspace-read-file-function context path)))
         (ws-root (macher-agent--context-workspace-root context))
         (skill-file (cond
                      ((and (file-directory-p path)
                            (file-exists-p (expand-file-name "SKILL.md" path)))
                       (expand-file-name "SKILL.md" path))
                      ((and (file-regular-p path)
                            (string-match-p "\\.md$" path))
                       path)
                      ((and in-ws-storage
                            (string-match-p "\\.md$" path))
                       path)
                      (t nil))))
    (when (and skill-file
               (or (not ws-root)
                   (not (macher-agent--path-in-workspace-p skill-file ws-root))
                   (macher-agent--read-workspace-or-disk context skill-file)))
      (let ((parsed (macher-agent-parse-skill-file skill-file context)))
        (when parsed
          (macher-agent--register-parsed-skill parsed skill-file context))))))

(defun macher-agent--try-load-skill-from-path (path context)
  "Attempt to load skill from PATH into CONTEXT and log any errors."
  (cl-check-type path string)
  (cl-check-type context macher-agent-context)
  (condition-case err
      (macher-agent--load-skill-from-path path context)
    (error
     (message "Error loading path %s: %S" path err))))

(defun macher-agent-api-register-skills-in-directory (skills-dir context)
  "Scan SKILLS-DIR for skill definition files and load them into CONTEXT."
  (cl-check-type skills-dir string)
  (cl-check-type context macher-agent-context)
  (let* ((expanded-dir (file-name-as-directory (file-truename (expand-file-name skills-dir))))
         (skills-subdir (file-name-as-directory (expand-file-name "skills" expanded-dir)))
         (ws-root (macher-agent--context-workspace-root context))
         (tracked (macher-agent--get-tracked-workspace-files context))
         (has-ws-skills-subdir
          (and ws-root tracked
               (cl-some (lambda (p)
                          (and (stringp p)
                               (string-prefix-p
                                skills-subdir
                                (file-truename (expand-file-name p ws-root)))))
                        tracked)))
         (target-dir (if (or (file-directory-p skills-subdir) has-ws-skills-subdir)
                         skills-subdir
                       expanded-dir))
         (has-ws-target
          (and ws-root tracked
               (cl-some (lambda (p)
                          (and (stringp p)
                               (string-prefix-p
                                target-dir
                                (file-truename (expand-file-name p ws-root)))))
                        tracked))))
    (when (or (file-directory-p target-dir) has-ws-target)
      (macher-agent--load-scripts-from-dir target-dir context)
      (let ((candidate-files (when (file-directory-p target-dir)
                               (directory-files target-dir t macher-agent--file-scan-regex))))
        (when (and ws-root tracked)
          (dolist (path tracked)
            (when-let* (((stringp path))
                        (abs-path (file-truename (expand-file-name path ws-root)))
                        ((string-prefix-p target-dir abs-path))
                        (rel (file-relative-name abs-path target-dir))
                        ((or (string-match-p "\\(?:\\`\\|/\\)SKILL\\.md\\'" abs-path)
                             (string-match-p "\\`[^/]+\\.md\\'" rel))))
              (push abs-path candidate-files))))
        (dolist (path (delete-dups candidate-files))
          (macher-agent--try-load-skill-from-path path context))))))

(defun macher-agent-initialize-commands (context)
  "Load flat markdown command files into CONTEXT with workspace precedence."
  (cl-check-type context macher-agent-context)
  (let ((extra-dirs
         (delete-dups
          (delq nil
                (append (bound-and-true-p macher-agent-plugin-skill-directories)
                        (bound-and-true-p macher-agent-skill-directories))))))
    (dolist (dir extra-dirs)
      (when (and (stringp dir) (file-directory-p dir))
        (let ((cmds-sibling (expand-file-name "../commands" dir))
              (cmds-child (expand-file-name "commands" dir)))
          (dolist (target-dir (list cmds-sibling cmds-child))
            (when (file-directory-p target-dir)
              (dolist (file (directory-files target-dir t "\\.md$"))
                (macher-agent--load-skill-from-path file context))))))))
  (when-let* ((root (macher-agent--context-workspace-root context))
              (cmds-dir (file-name-as-directory (expand-file-name "commands" root))))
    (let ((cmd-files (when (file-directory-p cmds-dir)
                       (directory-files cmds-dir t "\\.md\\'"))))
      (when-let* ((tracked (macher-agent--get-tracked-workspace-files context)))
        (dolist (path tracked)
          (when-let* (((stringp path))
                      (abs-path (file-truename (expand-file-name path root)))
                      ((string-prefix-p cmds-dir abs-path))
                      ((string-match-p "\\.md\\'" abs-path)))
            (push abs-path cmd-files))))
      (dolist (file (delete-dups cmd-files))
        (macher-agent--load-skill-from-path file context)))))

(defun macher-agent--initialize-skills-for-context (context)
  "Load, register, and synchronise skills into CONTEXT without mutating globals."
  (cl-check-type context macher-agent-context)
  (let* ((ws-root-init (macher-agent--context-workspace-root context))
         (macher-agent--active-tracked-files
          (and (functionp macher-agent-workspace-list-files-function)
               (funcall macher-agent-workspace-list-files-function context)))
         (macher-agent--active-ws-script-subdirs
          (when ws-root-init
            (let ((macher-agent--active-ws-script-subdirs 'unbound))
              (macher-agent--get-ws-script-subdirs ws-root-init))))
         (prev-skills (macher-agent-context-skills context))
         (local-reg (macher-agent-local-tools-table context))
         (stale-ws-keys nil)
         (stale-ws-names nil))
    (when (hash-table-p local-reg)
      (maphash (lambda (k v)
                 (when (and (macher-agent-tool-valid-p v)
                            (gethash v macher-agent--workspace-tool-markers))
                   (push k stale-ws-keys)
                   (push (gptel-tool-name v) stale-ws-names)))
               local-reg)
      (dolist (k stale-ws-keys)
        (remhash k local-reg)))
    (dolist (entry prev-skills)
      (when-let* ((sym (car-safe entry))
                  ((symbolp sym)))
        (cl-remprop sym 'macher-agent-preset-meta)))
    (setf (macher-agent-context-skills context) nil)
    (let* ((ws-root (macher-agent--context-workspace-root context))
           (bundled (macher-agent-resolve-bundled-skills-dir)))
      (when (and bundled (file-directory-p bundled))
        (macher-agent-api-register-skills-in-directory bundled context))
      (dolist (pdir (bound-and-true-p macher-agent-plugin-skill-directories))
        (cond
         ((and (stringp pdir) (file-directory-p pdir))
          (macher-agent-api-register-skills-in-directory pdir context))
         ((stringp pdir)
          (display-warning
           'macher-agent
           (format "Registered plugin skill directory does not exist on disk: %s" pdir)
           :warning))))
      (when (boundp 'macher-agent-skill-directories)
        (dolist (dir macher-agent-skill-directories)
          (when (and dir (file-directory-p dir))
            (macher-agent-api-register-skills-in-directory dir context))))
      (when ws-root
        (let* ((tracked (macher-agent--get-tracked-workspace-files context))
               (skills-dir (file-name-as-directory (expand-file-name "skills" ws-root)))
               (dot-skills-dir (file-name-as-directory (expand-file-name ".skills" ws-root)))
               (scripts-dir (file-name-as-directory (expand-file-name "scripts" ws-root)))
               (has-ws-under
                (lambda (dir)
                  (cl-some (lambda (p)
                             (and (stringp p)
                                  (string-prefix-p
                                   dir
                                   (file-truename (expand-file-name p ws-root)))))
                           tracked)))
               (has-skills (or (file-directory-p skills-dir) (funcall has-ws-under skills-dir)))
               (has-dot-skills (or (file-directory-p dot-skills-dir) (funcall has-ws-under dot-skills-dir)))
               (has-root-scripts (or (file-directory-p scripts-dir) (funcall has-ws-under scripts-dir))))
          (if (or has-skills has-dot-skills)
              (progn
                (when has-root-scripts
                  (let ((root-scripts (when (file-directory-p scripts-dir)
                                        (directory-files scripts-dir t "\\.el\\'"))))
                    (dolist (p tracked)
                      (when-let* (((stringp p))
                                  (abs-p (file-truename (expand-file-name p ws-root)))
                                  ((string-prefix-p scripts-dir abs-p))
                                  ((string-match-p "\\.el\\'" abs-p)))
                        (push abs-p root-scripts)))
                    (macher-agent--load-script-files
                     root-scripts t local-reg context)))
                (when has-skills
                  (macher-agent-api-register-skills-in-directory skills-dir context))
                (when has-dot-skills
                  (macher-agent-api-register-skills-in-directory dot-skills-dir context)))
            (when (or (file-directory-p ws-root) tracked)
              (macher-agent-api-register-skills-in-directory ws-root context)))))
      (macher-agent-initialize-commands context)
      (dolist (sname (delete-dups stale-ws-names))
        (let ((variants (macher-agent--tool-name-variants sname)))
          (unless (macher-agent--lookup-tool-in-table variants local-reg)
            (macher-agent--unregister-tool-from-gptel-tables (cons sname variants))
            (when-let* ((fallback (macher-agent--lookup-tool-in-table
                                   variants macher-agent-tools-registry)))
              (macher-agent-register-tool-in-gptel-tables
               fallback (or (gptel-tool-category fallback) "macher-agent"))))))
      (let ((merged (macher-agent-workspace-skills-alist context))
            (live-bufs (macher-agent--context-live-buffers context)))
        (dolist (entry prev-skills)
          (when-let* ((sym (car-safe entry))
                      ((symbolp sym))
                      ((not (assq sym merged))))
            (macher-agent--prune-skill-from-buffers sym (cons (current-buffer) live-bufs))))
        (macher-agent--sync-gptel-known-presets merged)
        (dolist (buf live-bufs)
          (when (and (buffer-live-p buf)
                     (not (eq buf (current-buffer)))
                     (or (local-variable-p 'gptel--known-presets buf)
                         (local-variable-p 'gptel-directives buf)
                         (buffer-local-value 'macher-agent-active-fsm buf)
                         (and (boundp 'gptel-mode)
                              (buffer-local-value 'gptel-mode buf))
                         (and (local-variable-p 'macher-agent-persistent-context buf)
                              (eq (buffer-local-value 'macher-agent-persistent-context buf)
                                  context))))
            (with-current-buffer buf
              (macher-agent--sync-gptel-known-presets merged))))
        (let ((sig (macher-agent--context-skills-signature context)))
          (setf (macher-agent-context-plugins context)
                (plist-put (copy-sequence (macher-agent-context-plugins context))
                           :skills-signature sig)))))))

(defun macher-agent-initialize-skills (&optional context)
  "Load, register, and synchronise skills into CONTEXT or global defaults."
  (interactive)
  (if (null context)
      (with-temp-buffer
        (setq-local gptel--known-presets
                    (copy-alist (default-value 'gptel--known-presets)))
        (setq-local gptel--known-tools
                    (copy-tree (default-value 'gptel--known-tools)))
        (setq-local gptel-directives
                    (copy-alist (default-value 'gptel-directives)))
        (dolist (entry (bound-and-true-p macher-agent-global-skills-alist))
          (when-let* ((sym (car-safe entry))
                      ((symbolp sym)))
            (cl-remprop sym 'macher-agent-preset-meta)))
        (let ((bootstrap-ctx (macher-agent-make-context :tools macher-agent-tools-registry)))
          (macher-agent-initialize-skills bootstrap-ctx)
          (setq macher-agent-global-skills-alist (macher-agent-context-skills bootstrap-ctx)))
        (setq-default gptel--known-tools (copy-tree gptel--known-tools))
        (setq-default gptel--known-presets (copy-alist gptel--known-presets))
        (setq-default gptel-directives (copy-alist gptel-directives)))
    (cl-check-type context macher-agent-context)
    (let* ((cur (current-buffer))
           (cur-ctx (and (local-variable-p 'macher-agent-persistent-context cur)
                         (buffer-local-value 'macher-agent-persistent-context cur)))
           (owner (macher-agent-context-owner-buffer context))
           (origin (macher-agent-context-origin-buffer context))
           (target-buf (cl-find-if #'buffer-live-p (list owner origin)))
           (compatible-cur-p
            (or (eq cur-ctx context)
                (eq cur owner)
                (eq cur origin)
                (and (null cur-ctx) (null target-buf)))))
      (if compatible-cur-p
          (macher-agent--initialize-skills-for-context context)
        (if target-buf
            (with-current-buffer target-buf
              (macher-agent--initialize-skills-for-context context))
          (with-temp-buffer
            (macher-agent--initialize-skills-for-context context)))))))

(defun macher-agent--stat-token (path)
  "Return a stat token `(MTIME SIZE)' for PATH, or a unique token if racy."
  (when-let* ((attrs (file-attributes path 'integer))
              (mtime (time-convert (file-attribute-modification-time attrs) t)))
    (if (and (< (or (cdr-safe mtime) 0) 1000000)
             (< (abs (float-time (time-subtract nil mtime))) 2.0))
        (list 'racy path (gensym))
      (list mtime (file-attribute-size attrs)))))

(defun macher-agent--scan-dir-signature (dir &optional include-root-md)
  "Return lightweight stat fingerprint for skill/script files under DIR.
When INCLUDE-ROOT-MD is non-nil, include top-level Markdown files."
  (when (and (stringp dir) (file-directory-p dir))
    (let* ((exp (file-name-as-directory (expand-file-name dir)))
           (sub-skills (file-name-as-directory (expand-file-name "skills" exp)))
           (target (if (file-directory-p sub-skills) sub-skills exp))
           (sig (list (cons target (macher-agent--stat-token target))))
           (scripts (expand-file-name "scripts" target))
           (cmds (expand-file-name "commands" exp)))
      (when (file-directory-p cmds)
        (push (cons cmds (macher-agent--stat-token cmds)) sig)
        (dolist (f (sort (directory-files cmds t "\\.md\\'") #'string<))
          (push (cons f (macher-agent--stat-token f)) sig)))
      (when (file-directory-p scripts)
        (push (cons scripts (macher-agent--stat-token scripts)) sig)
        (dolist (f (sort (directory-files scripts t "\\.el\\'") #'string<))
          (push (cons f (macher-agent--stat-token f)) sig)))
      (dolist (entry (sort (directory-files target t macher-agent--file-scan-regex) #'string<))
        (cond
         ((file-directory-p entry)
          (let ((sk (expand-file-name "SKILL.md" entry))
                (ss (expand-file-name "scripts" entry)))
            (when (file-exists-p sk)
              (push (cons sk (macher-agent--stat-token sk)) sig))
            (when (file-directory-p ss)
              (push (cons ss (macher-agent--stat-token ss)) sig)
              (dolist (f (sort (directory-files ss t "\\.el\\'") #'string<))
                (push (cons f (macher-agent--stat-token f)) sig)))))
         ((and (or include-root-md (not (eq target exp)) t)
               (string-match-p "\\.md\\'" entry))
          (push (cons entry (macher-agent--stat-token entry)) sig))))
      (nreverse sig))))

(defun macher-agent--scan-flat-dir-signature (dir regexp)
  "Return lightweight stat fingerprint for files matching REGEXP in DIR."
  (when (and (stringp dir) (file-directory-p dir))
    (let ((sig (list (cons dir (macher-agent--stat-token dir)))))
      (dolist (f (sort (directory-files dir t regexp) #'string<))
        (push (cons f (macher-agent--stat-token f)) sig))
      (nreverse sig))))

(defun macher-agent--context-skills-signature (context)
  "Compute live disk and VFS fingerprint of skill/script sources for CONTEXT.
Any on-disk or VFS-staged edit, creation, or deletion changes this value."
  (when (macher-agent-valid-context-p context)
    (let* ((ws-root (macher-agent--context-workspace-root context))
           (bundled (macher-agent-resolve-bundled-skills-dir))
           (plugin-dirs (bound-and-true-p macher-agent-plugin-skill-directories))
           (user-dirs (bound-and-true-p macher-agent-skill-directories))
           (tracked (macher-agent--get-tracked-workspace-files context))
           (vfs-skill-sig nil)
           (ws-disk-sig nil))
      (when ws-root
        (let ((sdir (expand-file-name "skills" ws-root))
              (dsdir (expand-file-name ".skills" ws-root))
              (scdir (expand-file-name "scripts" ws-root))
              (cdir (expand-file-name "commands" ws-root)))
          (setq ws-disk-sig
                (list (macher-agent--scan-dir-signature sdir t)
                      (macher-agent--scan-dir-signature dsdir t)
                      (macher-agent--scan-flat-dir-signature scdir "\\.el\\'")
                      (macher-agent--scan-flat-dir-signature cdir "\\.md\\'")
                      (unless (or (file-directory-p sdir) (file-directory-p dsdir))
                        (macher-agent--scan-dir-signature ws-root t))))))
      (when (and tracked (functionp macher-agent-workspace-read-file-function))
        (dolist (rel (sort (copy-sequence tracked) #'string<))
          (when (and (stringp rel)
                     (or (string-match-p "\\(?:\\`\\|/\\)SKILL\\.md\\'" rel)
                         (string-match-p "\\`\\.?skills/" rel)
                         (string-match-p "\\`commands/.*\\.md\\'" rel)
                         (string-match-p "\\`scripts/.*\\.el\\'" rel)))
            (let ((staged (funcall macher-agent-workspace-read-file-function context rel t)))
              (push (cons rel (and (stringp staged) (cons (length staged) (sxhash-equal staged))))
                    vfs-skill-sig)))))
      (list :bundled (cons bundled (macher-agent--scan-dir-signature bundled t))
            :plugins (mapcar (lambda (d) (cons d (macher-agent--scan-dir-signature d t)))
                             plugin-dirs)
            :user (mapcar (lambda (d) (cons d (macher-agent--scan-dir-signature d t)))
                          user-dirs)
            :ws-disk ws-disk-sig
            :ws-vfs (nreverse vfs-skill-sig)))))

(defun macher-agent-invalidate-skills-signature (context)
  "Clear cached `:skills-signature' on CONTEXT so the next turn reloads."
  (when (macher-agent-valid-context-p context)
    (let ((plugins (macher-agent-context-plugins context)))
      (when (plist-get plugins :skills-signature)
        (setf (macher-agent-context-plugins context)
              (plist-put (copy-sequence plugins) :skills-signature nil))))))

(defun macher-agent-initialize-skills-if-stale (context)
  "Initialise skills for CONTEXT only when disk or VFS skill sources changed.
Guarantees on-the-fly edits to any `SKILL.md', command, or script file
on disk or in the VFS trigger an immediate reload."
  (cl-check-type context macher-agent-context)
  (let* ((prev-sig (plist-get (macher-agent-context-plugins context) :skills-signature))
         (cur-sig (macher-agent--context-skills-signature context))
         (has-local-tables (and (local-variable-p 'gptel--known-presets)
                                (local-variable-p 'gptel--known-tools))))
    (if (and prev-sig
             cur-sig
             has-local-tables
             (macher-agent-context-skills context)
             (equal prev-sig cur-sig))
        nil
      (macher-agent-initialize-skills context)
      t)))

(defun macher-agent-refresh-skills-and-tools (context)
  "Reset buffer-local gptel tables and reload skills and tools for CONTEXT."
  (cl-check-type context macher-agent-context)
  (macher-agent-invalidate-skills-signature context)
  (unless (local-variable-p 'gptel--known-presets)
    (make-local-variable 'gptel--known-presets))
  (unless (local-variable-p 'gptel--known-tools)
    (make-local-variable 'gptel--known-tools))
  (unless (local-variable-p 'gptel-directives)
    (make-local-variable 'gptel-directives))
  (setq-local gptel--known-tools (copy-tree (default-value 'gptel--known-tools)))
  (setq-local gptel--known-presets (copy-alist (default-value 'gptel--known-presets)))
  (setq-local gptel-directives (copy-alist (default-value 'gptel-directives)))
  (macher-agent-initialize-skills context))

;;; Tool Normalisation

(defun macher-agent--select-resolved-tool (resolved _item)
  "Return a single-element list of RESOLVED when it is a valid tool struct."
  (when (macher-agent-tool-valid-p resolved)
    (list resolved)))

(defun macher-agent--resolve-tool-in-env (item)
  "Resolve tool ITEM using active workspace registry and environment context."
  (let* ((item-str (cond ((stringp item) item)
                         ((symbolp item) (symbol-name item))
                         (t (format "%s" item))))
         (ctx (macher-agent-resolve-context))
         (registry (if (macher-agent-valid-context-p ctx)
                       (macher-agent-local-tools-table ctx)
                     macher-agent-tools-registry))
         (skills-dir (when (macher-agent-valid-context-p ctx)
                       (macher-agent-context-project-root ctx)))
         (resolved (macher-agent-resolve-tool item-str registry skills-dir ctx)))
    (macher-agent--select-resolved-tool resolved item)))

(cl-defgeneric macher-agent-resolve-item (item)
  "Resolve tool representation ITEM into a list of gptel tool structs.")

(cl-defmethod macher-agent-resolve-item ((item cl-structure-object))
  "Resolve tool ITEM when it is a structure object."
  (when (macher-agent-tool-valid-p item) (list item)))

(cl-defmethod macher-agent-resolve-item ((item record))
  "Resolve tool ITEM when it is a record object."
  (when (macher-agent-tool-valid-p item) (list item)))

(cl-defmethod macher-agent-resolve-item ((item string))
  "Resolve tool ITEM when it is a string name."
  (macher-agent--resolve-tool-in-env item))

(cl-defmethod macher-agent-resolve-item ((item symbol))
  "Resolve tool ITEM when it is a symbol."
  (if (fboundp item)
      (let ((res (funcall item)))
        (if res
            (macher-agent-resolve-item res)
          (macher-agent--resolve-tool-in-env (symbol-name item))))
    (macher-agent--resolve-tool-in-env (symbol-name item))))

(cl-defmethod macher-agent-resolve-item ((item list))
  "Resolve tool ITEM when it is a list of tool representations."
  (cond
   ((null item) nil)
   ((and (consp item) (keywordp (car item)))
    (when (or (plist-member item :function)
              (plist-member item :name)
              (plist-member item :args))
      (list (apply #'gptel-make-tool item))))
   ((and (eq (car item) 'quote) (cdr item) (null (cddr item)))
    (macher-agent-resolve-item (cadr item)))
   (t
    (cl-mapcan #'macher-agent-resolve-item item))))

(cl-defmethod macher-agent-resolve-item ((item t))
  "Resolve tool ITEM using the fallback method."
  (when (macher-agent-tool-valid-p item)
    (list item)))

(defun macher-agent--deduplicate-tool (tool seen)
  "Deduplicate validated TOOL struct against SEEN hash table."
  (cl-check-type tool gptel-tool)
  (let* ((raw-name (macher-agent-canonical-tool-name tool))
         (canon-name (replace-regexp-in-string "-" "_" (substring-no-properties (format "%s" raw-name)))))
    (when (not (gethash canon-name seen))
      (puthash canon-name t seen)
      tool)))

(defun macher-agent-normalize-tools (tools)
  "Normalise, resolve, and deduplicate a mixed list of TOOLS."
  (when tools
    (let ((flat-resolved (delq nil (macher-agent-resolve-item tools)))
          (seen (make-hash-table :test 'equal))
          (unique nil))
      (dolist (tool flat-resolved)
        (when-let* ((deduped (macher-agent--deduplicate-tool tool seen)))
          (push deduped unique)))
      (nreverse unique))))

(defun macher-agent-resolve-to-struct (t-item)
  "Convert tool item T-ITEM into a single gptel tool structure."
  (car (macher-agent-normalize-tools t-item)))

;;; Preset and Payload Composition

(defun macher-agent--compose-merge-system-prompt (current-sys sym sys-spec)
  "Merge SYS-SPEC into CURRENT-SYS for skill SYM."
  (let* ((normalized-sym
          (cond
           ((symbolp sym) (symbol-name sym))
           ((stringp sym) sym)
           ((and (consp sym) (not (keywordp (car sym))))
            (if (symbolp (car sym))
                (symbol-name (car sym))
              "preset"))
           ((consp sym)
            (or (plist-get sym :name)
                (and (symbolp (plist-get sym :name-sym))
                     (symbol-name (plist-get sym :name-sym)))
                "preset"))
           (t "preset")))
         (cur (cond
               ((stringp current-sys) current-sys)
               ((listp current-sys) (string-join (delq nil current-sys) "\n---\n"))
               (t ""))))
    (cond
     ((null sys-spec) cur)
     ((and (consp sys-spec) (keywordp (car sys-spec)))
      (let ((modified (gptel--modify-value cur sys-spec)))
        (cond
         ((stringp modified) modified)
         ((listp modified) (string-join (delq nil modified) "\n---\n"))
         (t (format "%s" modified)))))
     (t
      (unless (or (stringp sys-spec)
                  (functionp sys-spec)
                  (and (consp sys-spec) (not (keywordp (car sys-spec)))))
        (signal 'wrong-type-argument `((or string function cons null) ,sys-spec)))
      (let* ((spec-str
              (cond
               ((functionp sys-spec)
                (let* ((arity (func-arity sys-spec))
                       (res (if (eql (cdr arity) 0)
                                (funcall sys-spec)
                              (funcall sys-spec cur))))
                  (if (stringp res) res (format "%s" res))))
               ((consp sys-spec)
                (string-join (delq nil (mapcar (lambda (x) (if (stringp x) x (format "%s" x))) sys-spec)) "\n"))
               ((stringp sys-spec) sys-spec)
               (t "")))
             (clean-spec (string-trim spec-str)))
        (if (or (string-empty-p clean-spec)
                (string-match-p (regexp-quote clean-spec) cur))
            cur
          (concat cur
                  (if (string-empty-p cur) "" "\n---\n")
                  (format "### Skill: %s\n%s\n" normalized-sym clean-spec))))))))

(defun macher-agent--compose-merge-tools (current-tools tools-spec)
  "Merge TOOLS-SPEC into CURRENT-TOOLS without polluting global registries."
  (let* ((effective-spec
          (if (and current-tools
                   (not (and (consp tools-spec) (keywordp (car tools-spec)))))
              (list :append (if (listp tools-spec) tools-spec (list tools-spec)))
            tools-spec))
         (merged-tools (gptel--modify-value current-tools effective-spec))
         (make-anon-tool (lambda (plist)
                           (if (fboundp 'gptel--make-tool)
                               (apply #'gptel--make-tool plist)
                             (apply #'gptel-make-tool plist)))))
    (cond
     ((null merged-tools) nil)
     ((and (fboundp 'gptel-tool-p) (gptel-tool-p merged-tools))
      (list merged-tools))
     ((and (consp merged-tools) (keywordp (car merged-tools)))
      (list (funcall make-anon-tool merged-tools)))
     ((and (listp merged-tools)
           (not (and (consp merged-tools) (keywordp (car merged-tools))))
           (let ((single (ignore-errors (gptel-get-tool merged-tools))))
             (and single (fboundp 'gptel-tool-p) (gptel-tool-p single))))
      (let ((single (ignore-errors (gptel-get-tool merged-tools))))
        (if single (list single) nil)))
     ((listp merged-tools)
      (cl-loop for t-obj in merged-tools
               append (let* ((res (if (and (fboundp 'gptel-tool-p) (gptel-tool-p t-obj))
                                      t-obj
                                    (ignore-errors (gptel-get-tool t-obj)))))
                        (cond
                         ((and (fboundp 'gptel-tool-p) (gptel-tool-p res))
                          (list res))
                         ((and (consp t-obj) (keywordp (car t-obj)))
                          (list (funcall make-anon-tool t-obj)))
                         ((and (listp res) (not (and (fboundp 'gptel-tool-p) (gptel-tool-p res))))
                          res)
                         (t
                          (list (or res t-obj)))))))
     (t
      (list (if (and (fboundp 'gptel-tool-p) (gptel-tool-p merged-tools))
                merged-tools
              (or (ignore-errors (gptel-get-tool merged-tools)) merged-tools)))))))

(defun macher-agent-lookup-skill-spec (sym &optional context target-buf known strict-known)
  "Look up skill specification plist for SYM in TARGET-BUF, CONTEXT, and KNOWN.
When STRICT-KNOWN is non-nil, restrict preset table lookup to KNOWN."
  (if (and (consp sym) (keywordp (car sym)))
      sym
    (let* ((clean-sym (macher-agent-normalise-preset-name sym))
           (buf (or target-buf (current-buffer)))
           (ctx (or (and (macher-agent-valid-context-p context) context)
                    (macher-agent-resolve-context buf))))
      (when clean-sym
        (let ((known-spec
               (if strict-known
                   (alist-get clean-sym known)
                 (or (and known (alist-get clean-sym known))
                     (if (and (bufferp buf) (buffer-live-p buf)
                              (local-variable-p 'gptel--known-presets buf))
                         (or (alist-get clean-sym (buffer-local-value 'gptel--known-presets buf))
                             (and (default-boundp 'gptel--known-presets)
                                  (alist-get clean-sym (default-value 'gptel--known-presets))))
                       (or (alist-get clean-sym (bound-and-true-p gptel--known-presets))
                           (when (fboundp 'gptel-get-preset)
                             (ignore-errors (gptel-get-preset clean-sym))))))))
              (skill-spec
               (or (and (macher-agent-valid-context-p ctx)
                        (ignore-errors
                          (alist-get clean-sym (macher-agent-workspace-skills-alist ctx))))
                   (alist-get clean-sym (bound-and-true-p macher-agent-global-skills-alist)))))
          (when (or known-spec skill-spec)
            (macher-agent-merge-preset-meta clean-sym known-spec skill-spec)))))))

(defun macher-agent-validate-activatable-skill (sym &optional context target-buf)
  "Return skill spec for SYM in CONTEXT and TARGET-BUF, signaling if invalid."
  (let ((spec (macher-agent-lookup-skill-spec sym context target-buf)))
    (unless spec
      (error "Skill '%s' not found in known skills" sym))
    (when (plist-get spec :is-command)
      (error "Command '%s' is not an activatable skill" sym))
    spec))

(defun macher-agent-set-active-boot-directive (boot-directive)
  "Set buffer-local boot directive and one-turn force flag from BOOT-DIRECTIVE."
  (setq-local macher-agent-boot-directive boot-directive)
  (setq-local macher-agent-force-boot-directive
              (and (stringp boot-directive)
                   (not (string-empty-p (string-trim boot-directive)))
                   t)))

(defun macher-agent-primary-preset-symbol (presets &optional context target-buf single-lead-only)
  "Return primary or last `:exclusive' preset symbol in PRESETS.
Inspects CONTEXT and TARGET-BUF; when SINGLE-LEAD-ONLY is non-nil,
only defaults to the first preset when PRESETS has length 1."
  (when presets
    (let ((lead (when (or (not single-lead-only) (= (length presets) 1))
                  (macher-agent-normalise-preset-name (car presets)))))
      (dolist (p presets lead)
        (when-let* ((psym (macher-agent-normalise-preset-name p))
                    (pspec (macher-agent-lookup-skill-spec psym context target-buf))
                    ((plist-get pspec :exclusive)))
          (setq lead psym))))))

(defun macher-agent--resolve-preset-or-tool (sym known)
  "Resolve SYM against KNOWN presets and tool registries."
  (when sym
    (cond
     ((and (fboundp 'gptel-tool-p) (gptel-tool-p sym))
      (cons 'tool sym))
     ((and (consp sym) (keywordp (car sym)))
      (if (or (plist-member sym :function) (plist-member sym :args))
          (cons 'tool sym)
        (cons 'preset sym)))
     (t
      (let* ((str (if (symbolp sym) (symbol-name sym) (format "%s" sym)))
             (clean-str (replace-regexp-in-string "^@+" "" str)))
        (if-let* ((spec (macher-agent-lookup-skill-spec clean-str nil nil known)))
            (cons 'preset spec)
          (when-let*
              ((tool
                (when (fboundp 'gptel-get-tool)
                  (or (ignore-errors (gptel-get-tool clean-str))
                      (ignore-errors (gptel-get-tool (replace-regexp-in-string "-" "_" clean-str)))
                      (ignore-errors (gptel-get-tool (replace-regexp-in-string "_" "-" clean-str)))))))
            (cons 'tool tool))))))))

(defvar macher-agent-preset-pipeline-functions
  '(macher-agent-preset-pipe--exclusive
    macher-agent-preset-pipe--system
    macher-agent-preset-pipe--tools
    macher-agent-preset-pipe--boot
    macher-agent-preset-pipe--parameters)
  "Pipeline functions for preset payload composition.")

(defun macher-agent-preset-pipe--exclusive (state item)
  "Apply the `:exclusive' preset modifier in ITEM to STATE."
  (pcase item
    ((or `(preset ,_sym ,spec)
         `(exclusive-reset ,_sym ,spec))
     (if (plist-get spec :exclusive)
         (let ((st (copy-sequence state)))
           (setq st (plist-put st :system nil))
           (setq st (plist-put st :tools nil))
           (setq st (plist-put st :boot-directive nil))
           (setq st (plist-put st :request-params nil))
           (setq st (plist-put st :server-tools nil))
           st)
       state))
    (_ state)))

(defun macher-agent-preset-pipe--system (state item)
  "Merge the system prompt specification in ITEM into STATE."
  (pcase item
    (`(preset ,sym ,spec)
     (if-let* ((sys-spec (or (plist-get spec :system)
                             (plist-get spec :system-message))))
         (plist-put state :system
                    (macher-agent--compose-merge-system-prompt
                     (plist-get state :system) sym sys-spec))
       state))
    (_ state)))

(defun macher-agent-preset-pipe--tools (state item)
  "Merge allowed tools, server tools, or standalone tool in ITEM into STATE."
  (pcase item
    (`(preset ,_sym ,spec)
     (let ((st state))
       (when-let* ((tools-spec (or (plist-get spec :tools)
                                   (plist-get spec :allowed-tools))))
         (setq st (plist-put st :tools
                             (macher-agent--compose-merge-tools
                              (plist-get st :tools) tools-spec))))
       (when-let* ((srv-names (macher-agent--normalize-server-tool-names
                               (plist-get spec :server-tools)))
                   ((functionp macher-agent-resolve-server-tool-function)))
         (let ((srv-tools
                (delq nil
                      (mapcar (lambda (tname)
                                (funcall macher-agent-resolve-server-tool-function tname))
                              srv-names))))
           (when srv-tools
             (setq st (plist-put st :tools
                                 (macher-agent--compose-merge-tools
                                  (plist-get st :tools)
                                  (list :append srv-tools)))))))
       st))
    (`(tool ,tool-obj)
     (let* ((canonical-tool
             (cond
              ((and (fboundp 'gptel-tool-p) (gptel-tool-p tool-obj)) tool-obj)
              ((stringp tool-obj) (ignore-errors (gptel-get-tool tool-obj)))
              ((symbolp tool-obj) (ignore-errors (gptel-get-tool (symbol-name tool-obj))))
              ((consp tool-obj) (ignore-errors (gptel-get-tool (plist-get tool-obj :name))))
              (t nil))))
       (if canonical-tool
           (plist-put state :tools
                      (macher-agent--compose-merge-tools
                       (plist-get state :tools)
                       (list :append (list canonical-tool))))
         state)))
    (_ state)))

(defun macher-agent-preset-pipe--boot (state item)
  "Merge boot directive specification in ITEM into STATE."
  (pcase item
    (`(preset ,_sym ,spec)
     (if-let* ((bd (plist-get spec :boot-directive)))
         (plist-put state :boot-directive bd)
       state))
    (_ state)))

(defun macher-agent-preset-pipe--parameters (state item)
  "Merge model and backend parameters in ITEM into STATE."
  (pcase item
    (`(preset ,_sym ,spec)
     (let* ((st state)
            (cur-backend (plist-get st :backend))
            (cur-model (plist-get st :model))
            (new-model (plist-get spec :model))
            (new-backend (plist-get spec :backend)))
       (when (or new-model new-backend)
         (pcase-let ((`(,resolved-backend . ,resolved-model)
                      (macher-agent-resolve-model-and-backend
                       cur-backend cur-model new-backend new-model)))
           (when (or resolved-backend (plist-member st :backend))
             (setq st (plist-put st :backend resolved-backend)))
           (when (or resolved-model (plist-member st :model))
             (setq st (plist-put st :model resolved-model)))))
       (dolist (key '(:temperature :max-tokens))
         (when-let* ((val (plist-get spec key)))
           (setq st (plist-put st key val))))
       (when (plist-member spec :request-params)
         (setq st (plist-put st :request-params (plist-get spec :request-params))))
       (when (plist-member spec :server-tools)
         (setq st (plist-put st :server-tools
                             (macher-agent--normalize-server-tool-names
                              (plist-get spec :server-tools)))))
       st))
    (_ state)))

(defun macher-agent--flatten-preset-dependencies (inline-presets known)
  "Flatten INLINE-PRESETS and parent dependencies using KNOWN."
  (let ((result nil)
        (visited nil))
    (cl-labels
        ((flatten-item (sym)
           (cond
            ((and (symbolp sym) (member sym visited))
             nil)
            (t
             (when (symbolp sym)
               (push sym visited))
             (pcase (macher-agent--resolve-preset-or-tool sym known)
               (`(preset . ,spec)
                (let* ((parents (plist-get spec :parents))
                       (exclusive (plist-get spec :exclusive)))
                  (if (and exclusive parents)
                      (progn
                        (push (list 'exclusive-reset sym (list :exclusive t)) result)
                        (dolist (parent (if (listp parents) parents (list parents)))
                          (flatten-item parent))
                        (let ((clean-spec (copy-sequence spec)))
                          (setq clean-spec (plist-put clean-spec :exclusive nil))
                          (push (list 'preset sym clean-spec) result)))
                    (when parents
                      (dolist (parent (if (listp parents) parents (list parents)))
                        (flatten-item parent)))
                    (push (list 'preset sym spec) result))))
               (`(tool . ,tool)
                (push (list 'tool tool) result))
               (_
                (display-warning 'macher-agent
                                 (format "Unknown or unresolvable preset/tool: %s" sym)
                                 :warning)))))))
      (dolist (sym inline-presets)
        (flatten-item sym))
      (nreverse result))))

(defun macher-agent-compose-payload (base-state inline-presets)
  "Compose a transmission payload by merging BASE-STATE with INLINE-PRESETS."
  (let* ((state (copy-sequence base-state))
         (known (plist-get base-state :known-presets))
         (flattened (macher-agent--flatten-preset-dependencies inline-presets known))
         (static-steps macher-agent-preset-pipeline-functions)
         (dynamic-steps (macher-agent-get-pipeline-steps 'preset-composition)))
    (setq state
          (cl-reduce
           (lambda (st item)
             (cl-reduce (lambda (s pipe-fn)
                          (if (functionp pipe-fn)
                              (funcall pipe-fn s item)
                            s))
                        static-steps
                        :initial-value st))
           flattened
           :initial-value state))
    (when dynamic-steps
      (setq state (plist-put state :resolved-items flattened))
      (setq state
            (seq-reduce (lambda (st dyn-fn)
                          (if (functionp dyn-fn)
                              (funcall dyn-fn st)
                            st))
                        dynamic-steps
                        state)))
    (setq state (plist-put state :tools
                           (macher-agent-normalize-tools (plist-get state :tools))))
    state))

(defun macher-agent-apply-payload-locally (payload)
  "Apply a composed PAYLOAD to the current buffer variables."
  (when payload
    (when (plist-member payload :system)
      (setq-local gptel-system-prompt (plist-get payload :system)))
    (when (plist-member payload :model)
      (setq-local gptel-model (plist-get payload :model)))
    (when-let* ((backend-val (plist-get payload :backend))
                (resolved-backend (macher-agent--resolve-backend backend-val)))
      (setq-local gptel-backend resolved-backend))
    (when (plist-member payload :temperature)
      (setq-local gptel-temperature (plist-get payload :temperature)))
    (when (plist-member payload :max-tokens)
      (setq-local gptel-max-tokens (plist-get payload :max-tokens)))
    (when (plist-member payload :request-params)
      (let ((rp (plist-get payload :request-params)))
        (if rp
            (progn
              (setq-local gptel--request-params rp)
              (setq-local macher-agent-preset-request-params rp))
          (kill-local-variable 'gptel--request-params)
          (setq-local macher-agent-preset-request-params nil))))
    (when (plist-member payload :tools)
      (setq-local gptel-tools (plist-get payload :tools)))
    (when (plist-member payload :boot-directive)
      (setq-local macher-agent-boot-directive (plist-get payload :boot-directive)))
    (run-hook-with-args 'macher-agent-apply-payload-hook payload)))

(defun macher-agent--preset-matches-system-p (spec parsed-sys &optional sym)
  "Return non-nil when preset SPEC matches PARSED-SYS for optional SYM."
  (let ((full-spec (if (and sym spec) (macher-agent-merge-preset-meta sym spec) spec)))
    (when (and (listp full-spec)
               (not (plist-get full-spec :is-command))
               (stringp parsed-sys)
               (not (string-empty-p parsed-sys)))
      (let ((sys (or (plist-get full-spec :system)
                     (plist-get full-spec :system-message))))
        (cond
         ((stringp sys)
          (equal sys parsed-sys))
         ((and sys (symbolp sys) (not (functionp sys)))
          (equal (alist-get sys (bound-and-true-p gptel-directives)) parsed-sys))
         ((and (consp sys) (not (keywordp (car sys))))
          (equal (car-safe (gptel--parse-directive sys)) parsed-sys))
         (t nil))))))

(defun macher-agent-sync-preset-before-save ()
  "Synchronise `gptel--preset' with the active skill prompt prior to saving."
  (let* ((parsed-sys (car-safe (gptel--parse-directive gptel-system-prompt)))
         (cur-sym (bound-and-true-p gptel--preset))
         (cur-spec (and cur-sym
                        (fboundp 'gptel-get-preset)
                        (ignore-errors (gptel-get-preset cur-sym)))))
    (if (and cur-spec (macher-agent--preset-matches-system-p cur-spec parsed-sys cur-sym))
        (when (and (bound-and-true-p macher-agent-presets)
                   (not (eq (macher-agent-normalise-preset-name cur-sym)
                            (macher-agent-primary-preset-symbol macher-agent-presets))))
          (setq-local macher-agent-presets nil))
      (let* ((lead-sym (car-safe (bound-and-true-p macher-agent-presets)))
             (lead-spec (and (symbolp lead-sym)
                             (fboundp 'gptel-get-preset)
                             (ignore-errors (gptel-get-preset lead-sym)))))
        (cond
         ((and lead-spec (macher-agent--preset-matches-system-p lead-spec parsed-sys lead-sym))
          (setq-local gptel--preset lead-sym))
         ((and (stringp parsed-sys)
               (not (string-empty-p parsed-sys))
               (bound-and-true-p gptel--known-presets))
          (when-let* ((match (cl-find-if
                              (lambda (entry)
                                (and (symbolp (car entry))
                                     (macher-agent--preset-matches-system-p
                                      (cdr entry) parsed-sys (car entry))))
                              gptel--known-presets)))
            (setq-local gptel--preset (car match)))))))))

(defun macher-agent-persist-missing-preset-tools ()
  "Persist active `gptel-tools' on save when `gptel--preset' omits `:tools'.
Upstream `gptel--preset-mismatch-value' evaluates to nil whenever a preset
spec lacks `:tools', causing `gptel--save-state' to drop active tools."
  (when (and (bound-and-true-p gptel-mode)
             (bound-and-true-p gptel--preset)
             (bound-and-true-p gptel-tools))
    (let ((preset-spec (and (fboundp 'gptel-get-preset)
                            (ignore-errors (gptel-get-preset gptel--preset)))))
      (when (and preset-spec
                 (null (plist-get preset-spec :tools)))
        (let ((tool-names
               (cl-loop for tl in gptel-tools
                        when (and (fboundp 'gptel-tool-p) (gptel-tool-p tl))
                        collect (gptel-tool-name tl))))
          (when tool-names
            (if (derived-mode-p 'org-mode)
                (org-with-wide-buffer
                 (org-entry-put (point-min) "GPTEL_TOOLS"
                                (string-join tool-names " ")))
              (let ((print-escape-newlines t))
                (save-excursion
                  (save-restriction
                    (add-file-local-variable 'gptel--tool-names tool-names)))))))))))

(defun macher-agent-apply-preset (preset-or-presets)
  "Apply validated PRESET-OR-PRESETS list to buffer-local variables."
  (let* ((presets (if (listp preset-or-presets) preset-or-presets (list preset-or-presets)))
         (base-state (list :model gptel-model
                           :backend (bound-and-true-p gptel-backend)
                           :system (bound-and-true-p gptel-system-prompt)
                           :temperature (bound-and-true-p gptel-temperature)
                           :max-tokens (bound-and-true-p gptel-max-tokens)
                           :request-params (when (local-variable-p 'gptel--request-params)
                                             gptel--request-params)
                           :tools gptel-tools
                           :known-presets (bound-and-true-p gptel--known-presets)))
         (payload (macher-agent-compose-payload base-state presets)))
    (when presets
      (let* ((known (plist-get base-state :known-presets))
             (primary-sym (macher-agent-primary-preset-symbol presets))
             (spec (when primary-sym
                     (macher-agent-lookup-skill-spec primary-sym)))
             (raw-sys (or (plist-get spec :system) (plist-get spec :system-message)))
             (boot-dir (plist-get spec :boot-directive)))
        (if (and primary-sym
                 (not (plist-get spec :is-command))
                 (or (alist-get primary-sym known)
                     (and (fboundp 'gptel-get-preset)
                          (ignore-errors (gptel-get-preset primary-sym)))))
            (setq-local gptel--preset primary-sym)
          (setq-local gptel--preset nil))
        (when (stringp raw-sys)
          (setq payload (plist-put payload :system raw-sys)))
        (when (and boot-dir (not (plist-member payload :boot-directive)))
          (setq payload (plist-put payload :boot-directive boot-dir)))))
    (macher-agent-apply-payload-locally payload)
    payload))

(defun macher-agent-use-skill (skill &optional buf)
  "Attach SKILL to live BUF, validating that it is a non-command skill."
  (interactive "sSkill: ")
  (let* ((target-buf (or buf (current-buffer)))
         (raw-list (ensure-list skill))
         (skill-list (delq nil (mapcar #'macher-agent-normalise-preset-name raw-list))))
    (cl-check-type target-buf buffer)
    (when (buffer-live-p target-buf)
      (with-current-buffer target-buf
        (let ((ctx (macher-agent-resolve-context target-buf))
              (has-exclusive nil))
          (dolist (sym skill-list)
            (let ((spec (macher-agent-validate-activatable-skill sym ctx target-buf)))
              (when (plist-get spec :exclusive)
                (setq has-exclusive t))))
          (when (or has-exclusive
                    (bound-and-true-p macher-agent-preset-request-params))
            (kill-local-variable 'gptel--request-params)
            (setq-local macher-agent-preset-request-params nil))
          (when has-exclusive
            (setq-local gptel-tools nil)
            (run-hook-with-args 'macher-agent-preset-cleared-hook target-buf ctx))
          (setq-local macher-agent-presets skill-list)
          (let ((payload (macher-agent-apply-preset skill-list)))
            (macher-agent-set-active-boot-directive
             (plist-get payload :boot-directive)))
          (when (functionp macher-agent-mid-turn-recompile-function)
            (funcall macher-agent-mid-turn-recompile-function target-buf ctx)))))))

(defun macher-agent-current-gptel-preset (&optional buf)
  "Return active `gptel' preset symbol for BUF, defaulting to `current-buffer'."
  (let ((target (or buf (current-buffer))))
    (when (and (bufferp target) (buffer-live-p target))
      (buffer-local-value 'gptel--preset target))))

(provide 'macher-agent-presets)
;;; macher-agent-presets.el ends here
