;;; git.el --- Read-only Git and pull tool for Macher Agent -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)
(require 'gptel)
(require 'macher-agent-core)
(require 'macher-agent-tools)
(require 'macher-agent-vfs)

(setq macher-agent-git-tool
      (gptel-make-tool
       :name "git"
       :description "Run read-only git inspection commands (such as status, log, diff, show, branch, tag, blame, grep, ls-files, rev-parse) or `pull` directly in the workspace root without invoking a shell. Refuses to execute if the VFS has in-flight changes covering git-tracked files."
       :category "execution"
       :include nil
       :args '((:name "subcommand"
                :type "string"
                :description "Git subcommand to run. Permitted subcommands: status, log, diff, show, branch (read-only flags only), tag (list/verify only), remote (list/show/get-url only), config (list/get only), rev-parse, rev-list, ls-files, ls-tree, ls-remote, cat-file, blame, grep, describe, shortlog, reflog (show/exists only), stash (list/show only), worktree (list only), submodule (status/summary only), merge-base, name-rev, for-each-ref, show-ref, symbolic-ref (read-only), diff-tree, diff-files, diff-index, count-objects, fsck, verify-commit, verify-tag, whatchanged, and pull.")
               (:name "args"
                :type "array"
                :items (:type "string")
                :optional t
                :description "Optional array of string arguments passed directly to the git subcommand (for example [\"-n\" \"10\" \"--oneline\"]).")
               (:name "cwd"
                :type "string"
                :optional t
                :description "Optional workspace-relative subdirectory to run git in (defaults to '.')."))
       :async t
       :function (macher-agent-with-presentation-context (subcommand &optional args cwd)
                   (let ((thunk (funcall (get 'macher-agent-git-tool 'ptc-function)
                                         subcommand args cwd context)))
                     (funcall thunk callback))
                   nil)))

(put 'macher-agent-git-tool 'ptc-function
     (lambda (subcommand &optional args cwd context _root)
       (cl-labels
           ((resolve-ctx (explicit)
              (or (and (macher-agent-valid-context-p explicit) explicit)
                  (and (macher-agent-valid-context-p (bound-and-true-p macher-agent-persistent-context))
                       (bound-and-true-p macher-agent-persistent-context))
                  (macher-agent-resolve-context (current-buffer))
                  (when (fboundp 'macher-agent-get-active-fsm)
                    (when-let* ((fsm (macher-agent-get-active-fsm)))
                      (macher-agent-resolve-context fsm)))
                  (macher-agent-resolve-context nil)))
            (canon-file-path (raw-path)
              (let* ((exp (expand-file-name raw-path))
                     (dir (file-name-directory exp))
                     (nondir (file-name-nondirectory exp)))
                (if (and dir (file-exists-p dir))
                    (expand-file-name nondir (file-name-as-directory (file-truename dir)))
                  exp)))
            (vfs-modified-file-paths (ctx ws-root)
              (let* ((contents (when (fboundp 'macher-agent-vfs-context-contents)
                                 (macher-agent-vfs-context-contents ctx)))
                     (buf-entries (when (fboundp 'macher-agent-vfs--buffers-entries)
                                    (macher-agent-vfs--buffers-entries ctx)))
                     (file-mods (cl-remove-if-not #'macher-agent-vfs-entry-modified-p contents))
                     (buf-mods (cl-remove-if-not #'macher-agent-vfs-entry-modified-p buf-entries))
                     (paths nil))
                (dolist (entry file-mods)
                  (when-let* ((p (macher-agent-vfs-entry-path entry)))
                    (let ((abs (if (file-name-absolute-p p)
                                   p
                                 (expand-file-name p ws-root))))
                      (push (canon-file-path abs) paths))))
                (dolist (entry buf-mods)
                  (when-let* ((p (macher-agent-vfs-entry-path entry))
                              (b (get-buffer p))
                              (bf (buffer-file-name b)))
                    (push (canon-file-path bf) paths)))
                (delete-dups (nreverse paths))))
            (run-git-async (dir argv env-list timeout-secs on-done)
              (let* ((default-directory dir)
                     (process-environment env-list)
                     (out-buf (generate-new-buffer " *macher-git*"))
                     (resolved nil)
                     (timer nil)
                     (proc nil))
                (condition-case err
                    (progn
                      (setq proc
                            (make-process
                             :name "macher-git"
                             :buffer out-buf
                             :noquery t
                             :connection-type 'pipe
                             :command argv
                             :sentinel
                             (lambda (p _event)
                               (when (and (not resolved)
                                          (memq (process-status p) '(exit signal)))
                                 (setq resolved t)
                                 (when (timerp timer)
                                   (cancel-timer timer))
                                 (let ((code (process-exit-status p))
                                       (raw-out (if (buffer-live-p out-buf)
                                                    (with-current-buffer out-buf
                                                      (buffer-string))
                                                  "")))
                                   (when (buffer-live-p out-buf)
                                     (kill-buffer out-buf))
                                   (funcall on-done code raw-out nil))))))
                      (setq timer
                            (run-at-time
                             timeout-secs nil
                             (lambda ()
                               (unless resolved
                                 (setq resolved t)
                                 (when (and proc (process-live-p proc))
                                   (kill-process proc))
                                 (when (buffer-live-p out-buf)
                                   (kill-buffer out-buf))
                                 (funcall on-done -1 "" 'timeout))))))
                  (error
                   (unless resolved
                     (setq resolved t)
                     (when (timerp timer)
                       (cancel-timer timer))
                     (when (buffer-live-p out-buf)
                       (kill-buffer out-buf))
                     (funcall on-done -1 (error-message-string err) 'start-error))))))
            (check-tracked-in-flight (ctx ws-root target-dir env-list on-result)
              (let ((cand-paths (vfs-modified-file-paths ctx ws-root)))
                (if (null cand-paths)
                    (funcall on-result nil)
                  (run-git-async
                   target-dir
                   (list "git" "rev-parse" "--show-toplevel")
                   env-list
                   10
                   (lambda (rev-code rev-out rev-err)
                     (if (or rev-err (/= rev-code 0))
                         (funcall on-result nil)
                       (let* ((raw-root (string-trim rev-out))
                              (git-root (and (not (string-empty-p raw-root))
                                             (file-directory-p raw-root)
                                             (file-name-as-directory (file-truename raw-root))))
                              (rel-paths
                               (when git-root
                                 (delq nil
                                       (mapcar (lambda (abs)
                                                 (when (string-prefix-p git-root abs)
                                                   (file-relative-name abs git-root)))
                                               cand-paths)))))
                         (if (null rel-paths)
                             (funcall on-result nil)
                           (run-git-async
                            git-root
                            (append (list "git" "ls-files" "-z" "--") rel-paths)
                            env-list
                            10
                            (lambda (ls-code ls-out ls-err)
                              (if (or ls-err (/= ls-code 0))
                                  (funcall on-result nil)
                                (funcall on-result (split-string ls-out "\0" t)))))))))))))
            (normalize-args (raw)
              (cond
               ((null raw) nil)
               ((vectorp raw) (append raw nil))
               ((listp raw) raw)
               (t 'invalid)))
            (dangerous-flag-p (arg)
              (or (string-match-p "\\`--\\(output\\|ext-diff\\|upload-pack\\|exec\\|receive-pack\\)\\(=\\|\\'\\)" arg)
                  (member arg '("-o"))))
            (flag-p (arg)
              (and (stringp arg)
                   (not (string= arg "--"))
                   (string-prefix-p "-" arg)))
            (short-flag-has-any-p (arg chars-regexp)
              (and (stringp arg)
                   (not (string-prefix-p "--" arg))
                   (string-prefix-p "-" arg)
                   (> (length arg) 1)
                   (string-match-p chars-regexp (substring arg 1))))
            (positional-args (arg-list value-flags)
              (let ((pos nil)
                    (expect-val nil)
                    (after-dd nil))
                (dolist (a arg-list)
                  (cond
                   (expect-val
                    (setq expect-val nil))
                   (after-dd
                    (push a pos))
                   ((string= a "--")
                    (setq after-dd t))
                   ((member a value-flags)
                    (setq expect-val t))
                   ((flag-p a) nil)
                   (t (push a pos))))
                (nreverse pos)))
            (validate-subcommand-and-args (sub arg-list)
              (let ((ro-simple
                     '("status" "log" "diff" "show" "rev-parse" "rev-list"
                       "ls-files" "ls-tree" "ls-remote" "cat-file" "blame"
                       "grep" "describe" "shortlog" "merge-base" "name-rev"
                       "for-each-ref" "show-ref" "diff-tree" "diff-files"
                       "diff-index" "count-objects" "fsck" "verify-commit"
                       "verify-tag" "whatchanged")))
                (cond
                 ((not (string-match-p "\\`[a-z][a-z-]*\\'" sub))
                  (format "Invalid git subcommand '%s'." sub))
                 ((cl-some #'dangerous-flag-p arg-list)
                  "Disallowed git flag detected (--output, --ext-diff, --upload-pack, --exec, or --receive-pack).")
                 ((member sub ro-simple) nil)
                 ((string= sub "pull")
                  (when (cl-some (lambda (a)
                                   (string-match-p "\\`--\\(upload-pack\\|exec\\)\\(=\\|\\'\\)" a))
                                 arg-list)
                    "Disallowed flag for 'git pull'."))
                 ((string= sub "branch")
                  (let ((bad-long '("--delete" "--move" "--copy" "--force"
                                    "--set-upstream-to" "--unset-upstream"
                                    "--edit-description" "--create-reflog"
                                    "--track" "--no-track"))
                        (has-list (cl-some (lambda (a)
                                             (or (member a '("-l" "--list"))
                                                 (short-flag-has-any-p a "l")))
                                           arg-list))
                        (pos (positional-args
                              arg-list
                              '("--contains" "--no-contains" "--merged" "--no-merged"
                                "--points-at" "--sort" "--format" "--abbrev"))))
                    (cond
                     ((cl-some (lambda (a)
                                 (or (member a bad-long)
                                     (string-prefix-p "--set-upstream-to=" a)
                                     (short-flag-has-any-p a "[dDmMcCfut]")))
                               arg-list)
                      "Mutating 'git branch' flags are not permitted.")
                     ((and pos (not has-list))
                      "Creating or modifying branches with positional arguments is not permitted (use --list to filter)."))))
                 ((string= sub "tag")
                  (let ((bad-long '("--annotate" "--sign" "--local-user"
                                    "--delete" "--force" "--file" "--edit"))
                        (has-read-mode (cl-some (lambda (a)
                                                  (or (member a '("-l" "--list" "-v" "--verify"))
                                                      (short-flag-has-any-p a "[lv]")))
                                                arg-list))
                        (pos (positional-args
                              arg-list
                              '("--contains" "--no-contains" "--merged" "--no-merged"
                                "--points-at" "--sort" "--format" "-n"))))
                    (cond
                     ((cl-some (lambda (a)
                                 (or (member a bad-long)
                                     (string-prefix-p "--local-user=" a)
                                     (short-flag-has-any-p a "[asudfmF]")))
                               arg-list)
                      "Mutating 'git tag' flags are not permitted.")
                     ((and pos (not has-read-mode))
                      "Creating tags is not permitted (use --list or --verify)."))))
                 ((string= sub "remote")
                  (let ((pos (positional-args arg-list nil)))
                    (unless (or (null pos)
                                (member (car pos) '("show" "get-url")))
                      (format "Mutating 'git remote %s' is not permitted (only listing, show, and get-url are allowed)."
                              (car pos)))))
                 ((string= sub "config")
                  (let ((read-flags '("--get" "--get-all" "--get-regexp" "--get-urlmatch" "-l" "--list"))
                        (bad-flags '("--unset" "--unset-all" "--add" "--replace-all"
                                     "--remove-section" "--rename-section" "-e" "--edit")))
                    (cond
                     ((cl-some (lambda (a)
                                 (or (member a bad-flags)
                                     (short-flag-has-any-p a "e")))
                               arg-list)
                      "Mutating 'git config' flags are not permitted.")
                     ((not (cl-some (lambda (a) (member a read-flags)) arg-list))
                      "'git config' requires an explicit read-only flag such as --get, --get-all, --get-regexp, or --list."))))
                 ((string= sub "reflog")
                  (let ((pos (positional-args arg-list nil)))
                    (unless (or (null pos)
                                (member (car pos) '("show" "exists")))
                      (format "Mutating 'git reflog %s' is not permitted (only show and exists are allowed)."
                              (car pos)))))
                 ((string= sub "symbolic-ref")
                  (let ((pos (positional-args arg-list nil)))
                    (cond
                     ((cl-some (lambda (a)
                                 (or (member a '("-d" "--delete"))
                                     (short-flag-has-any-p a "d")))
                               arg-list)
                      "Deleting symbolic refs is not permitted.")
                     ((/= (length pos) 1)
                      "'git symbolic-ref' is restricted to reading a single ref."))))
                 ((string= sub "stash")
                  (let ((pos (positional-args arg-list nil)))
                    (unless (and pos (member (car pos) '("list" "show")))
                      "Only read-only 'git stash list' and 'git stash show' are permitted.")))
                 ((string= sub "worktree")
                  (let ((pos (positional-args arg-list nil)))
                    (unless (and pos (string= (car pos) "list"))
                      "Only 'git worktree list' is permitted.")))
                 ((string= sub "submodule")
                  (let ((pos (positional-args arg-list nil)))
                    (unless (and pos (member (car pos) '("status" "summary")))
                      "Only 'git submodule status' and 'git submodule summary' are permitted.")))
                 (t
                  (format "Git subcommand '%s' is not permitted (only read-only operations and pull are allowed)."
                          sub)))))
            (resolve-cwd (ws-root rel-cwd)
              (let ((clean (if (and (stringp rel-cwd)
                                    (not (string-empty-p (string-trim rel-cwd))))
                               (string-trim rel-cwd)
                             ".")))
                (cond
                 ((or (file-name-absolute-p clean)
                      (string-match-p "\\(^\\|/\\)\\.\\.\\(/\\|$\\)" clean))
                  (cons nil (format "Invalid workspace-relative cwd '%s'." clean)))
                 (t
                  (let* ((canon-ws (file-name-as-directory (file-truename (expand-file-name ws-root))))
                         (cand (expand-file-name clean canon-ws)))
                    (if (not (file-directory-p cand))
                        (cons nil (format "Directory does not exist: '%s'." clean))
                      (let ((canon-cand (file-name-as-directory (file-truename cand))))
                        (if (not (string-prefix-p canon-ws canon-cand))
                            (cons nil (format "cwd '%s' escapes the workspace root." clean))
                          (cons canon-cand nil))))))))))
         (let* ((ctx-in-args (and (null context) (macher-agent-valid-context-p args)))
                (ctx-in-cwd (and (null context) (not ctx-in-args) (macher-agent-valid-context-p cwd)))
                (raw-args (if ctx-in-args nil args))
                (raw-cwd (if (or ctx-in-args ctx-in-cwd) nil cwd))
                (ctx (resolve-ctx (cond
                                   (ctx-in-args args)
                                   (ctx-in-cwd cwd)
                                   (t context))))
                (clean-sub (if (stringp subcommand) (string-trim subcommand) ""))
                (norm-args (normalize-args raw-args)))
           (lambda (resolve)
             (cond
              ((not (macher-agent-valid-context-p ctx))
               (funcall resolve "ERROR: No valid macher-agent workspace context found."))
              ((not (executable-find "git"))
               (funcall resolve "ERROR: 'git' executable not found in PATH."))
              ((eq norm-args 'invalid)
               (funcall resolve "ERROR: `args' must be an array/list of strings."))
              ((not (cl-every #'stringp norm-args))
               (funcall resolve "ERROR: Every element of `args' must be a string."))
              ((when-let* ((err-msg (validate-subcommand-and-args clean-sub norm-args)))
                 (funcall resolve (format "ERROR: %s" err-msg))
                 t))
              (t
               (let* ((ws-root (or (macher-agent--context-workspace-root ctx)
                                   (macher-agent-context-project-root ctx)))
                      (cwd-res (if (and (stringp ws-root) (file-directory-p ws-root))
                                   (resolve-cwd ws-root raw-cwd)
                                 (cons nil "Workspace root directory is missing or invalid."))))
                 (if (null (car cwd-res))
                     (funcall resolve (format "ERROR: %s" (cdr cwd-res)))
                   (let ((target-dir (car cwd-res))
                         (env-list
                          (append (list "GIT_TERMINAL_PROMPT=0"
                                        "GIT_PAGER=cat"
                                        "NO_COLOR=1")
                                  process-environment)))
                     (check-tracked-in-flight
                      ctx ws-root target-dir env-list
                      (lambda (tracked-dirty)
                        (if tracked-dirty
                            (funcall resolve
                                     (format "ERROR: Refusing to run 'git %s' because the VFS has in-flight changes covering tracked files (%s). Flush or discard VFS changes before running git."
                                             clean-sub (string-join tracked-dirty ", ")))
                          (run-git-async
                           target-dir
                           (append (list "git" "--no-pager" clean-sub) norm-args)
                           env-list
                           60
                           (lambda (code raw-out err-kind)
                             (cond
                              ((eq err-kind 'timeout)
                               (funcall resolve
                                        (format "ERROR: git %s timed out after 60 seconds."
                                                clean-sub)))
                              ((eq err-kind 'start-error)
                               (funcall resolve
                                        (format "ERROR: Failed to start git %s: %s"
                                                clean-sub raw-out)))
                              (t
                               (let* ((clean-out (string-trim-right
                                                  (replace-regexp-in-string "\r" "" raw-out)
                                                  "\n"))
                                      (max-chars (bound-and-true-p macher-agent-max-tool-output-chars))
                                      (final-out
                                       (if (and (integerp max-chars) (> (length clean-out) max-chars))
                                           (let ((half (/ max-chars 2)))
                                             (format "%s\n\n[... TRUNCATED %d CHARS ...]\n\n%s"
                                                     (substring clean-out 0 half)
                                                     (- (length clean-out) max-chars)
                                                     (substring clean-out (- (length clean-out) half))))
                                         clean-out)))
                                 (if (/= code 0)
                                     (funcall resolve
                                              (format "ERROR: git %s exited with code %d.\n%s"
                                                      clean-sub code
                                                      (if (string-empty-p final-out) "(no output)" final-out)))
                                   (funcall resolve
                                            (format "SUCCESS: git %s\n%s"
                                                    clean-sub
                                                    (if (string-empty-p final-out) "(no output)" final-out))))))))))))))))))))))
