;;; git.el --- Read-only Git and pull tool for Macher Agent -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)
(require 'gptel)
(require 'macher-agent-core)
(require 'macher-agent-sandbox)
(require 'macher-agent-vfs)

(setq macher-agent-git-tool
      (let ((allowed-subs
             '("status" "log" "diff" "show" "branch" "tag" "remote" "config"
               "rev-parse" "rev-list" "ls-files" "ls-tree" "ls-remote"
               "cat-file" "blame" "grep" "describe" "shortlog" "reflog"
               "stash" "worktree" "submodule" "merge-base" "name-rev"
               "for-each-ref" "show-ref" "symbolic-ref" "diff-tree"
               "diff-files" "diff-index" "count-objects" "fsck"
               "verify-commit" "verify-tag" "whatchanged" "pull"))
            (git-env '("GIT_TERMINAL_PROMPT=0" "GIT_PAGER=cat" "NO_COLOR=1")))
        (cl-labels
            ((canon-file-path (raw-path)
               (let* ((exp (expand-file-name raw-path))
                      (dir (file-name-directory exp))
                      (nondir (file-name-nondirectory exp)))
                 (if (and dir (file-exists-p dir))
                     (expand-file-name nondir (file-name-as-directory (file-truename dir)))
                   exp)))
             (vfs-modified-file-paths (ctx ws-root)
               (let* ((contents (when (fboundp 'macher-agent-vfs-context-contents)
                                  (macher-agent-vfs-context-contents ctx)))
                      (buf-entries (when (fboundp 'macher-agent-vfs-buffer-entries)
                                     (macher-agent-vfs-buffer-entries ctx)))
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
             (dangerous-flag-p (arg)
               (or (string-match-p
                    "\\`--\\(output\\|ext-diff\\|upload-pack\\|exec\\|receive-pack\\)\\(=\\|\\'\\)"
                    arg)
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
                    (expect-val (setq expect-val nil))
                    (after-dd (push a pos))
                    ((string= a "--") (setq after-dd t))
                    ((member a value-flags) (setq expect-val t))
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
             (check-tracked-in-flight (ctx ws-root work-dir sub _args cont)
               (let ((cand-paths (vfs-modified-file-paths ctx ws-root)))
                 (if (null cand-paths)
                     (funcall cont nil)
                   (macher-agent-sandbox-run-cli
                    '("git" "rev-parse" "--show-toplevel")
                    (lambda (rev-res)
                      (let* ((raw-root (when (and (stringp rev-res)
                                                  (not (string-prefix-p "ERROR" rev-res)))
                                         (string-trim rev-res)))
                             (git-root (and raw-root
                                            (not (string-empty-p raw-root))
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
                            (funcall cont nil)
                          (macher-agent-sandbox-run-cli
                           (append (list "git" "-C" git-root "ls-files" "-z" "--") rel-paths)
                           (lambda (ls-res)
                             (let ((tracked
                                    (when (and (stringp ls-res)
                                               (not (string-prefix-p "ERROR" ls-res)))
                                      (split-string ls-res "\0" t))))
                               (if tracked
                                   (funcall cont
                                            (format "Refusing to run 'git %s' because the VFS has in-flight changes covering tracked files (%s). Flush or discard VFS changes before running git."
                                                    sub (string-join tracked ", ")))
                                 (funcall cont nil))))
                           :context ctx
                           :workdir :workspace
                           :cwd work-dir
                           :env git-env
                           :timeout 10
                           :handoff nil))))
                    :context ctx
                    :workdir :workspace
                    :cwd work-dir
                    :env git-env
                    :timeout 10
                    :handoff nil)))))
          (gptel-make-tool
           :name "git"
           :description "Run read-only git inspection commands (such as status, log, diff, show, branch, tag, blame, grep, ls-files, rev-parse) or `pull` directly in the workspace root without invoking a shell. Refuses to execute if the VFS has in-flight changes covering git-tracked files."
           :category "execution"
           :include nil
           :args (macher-agent-sandbox-cli-args
                  :subcommand-desc "Git subcommand to run. Permitted subcommands: status, log, diff, show, branch (read-only flags only), tag (list/verify only), remote (list/show/get-url only), config (list/get only), rev-parse, rev-list, ls-files, ls-tree, ls-remote, cat-file, blame, grep, describe, shortlog, reflog (show/exists only), stash (list/show only), worktree (list only), submodule (status/summary only), merge-base, name-rev, for-each-ref, show-ref, symbolic-ref (read-only), diff-tree, diff-files, diff-index, count-objects, fsck, verify-commit, verify-tag, whatchanged, and pull."
                  :args-desc "Optional array of string arguments passed directly to the git subcommand (for example [\"-n\" \"10\" \"--oneline\"]).")
           :async t
           :function (macher-agent-sandbox-make-cli-function
                      :command "git"
                      :allowed-subcommands allowed-subs
                      :base-args '("--no-pager")
                      :workdir :workspace
                      :env git-env
                      :timeout 60
                      :validate-fn #'validate-subcommand-and-args
                      :preflight-fn #'check-tracked-in-flight)))))
