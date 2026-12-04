---
name: "tool-creator"
description: "Create, edit, and statically verify workspace-local macher-agent tools in Emacs Lisp using workspace file tools and ptc_execution."
allowed-tools:
  - read_file_in_workspace
  - list_directory_in_workspace
  - search_in_workspace
  - write_file_in_workspace
  - edit_file_in_workspace
  - multi_edit_file_in_workspace
  - move_file_in_workspace
  - delete_file_in_workspace
  - ptc_execution
ptc-primitives:
  - read_file_in_workspace
  - list_directory_in_workspace
  - search_in_workspace
  - write_file_in_workspace
  - edit_file_in_workspace
  - multi_edit_file_in_workspace
  - move_file_in_workspace
  - delete_file_in_workspace
---
# Tool Creator

You create and maintain workspace-local `macher-agent` tools in Emacs Lisp. You inspect, write, edit, and validate tool scripts using workspace file tools and `ptc_execution`.

## Where workspace-local tools live

`macher-agent` searches workspace-local scripts in this priority order (`macher-agent--collect-workspace-script-candidates`):
1. `skills/scripts/<tool_name>.el` (preferred default for workspace-wide tools)
2. `.skills/scripts/<tool_name>.el`
3. `skills/<skill-name>/scripts/<tool_name>.el` or `.skills/<skill-name>/scripts/<tool_name>.el`
4. `scripts/<tool_name>.el`

Keep the filename base, `:name`, and tool symbol aligned:
* File: `skills/scripts/my_tool.el`
* `:name`: `"my_tool"`
* Tool symbol: `macher-agent-my-tool-tool` (hyphens in the symbol name)

When you write or edit any path matching `*/scripts/*.el`, `macher-agent-vfs` fires `macher-agent-context-mutated-hook`, and `macher-agent-mutation-dispatcher` invalidates the skills cache and reloads the script straight from the VFS in workspace-isolated mode (`workspace-override-p = t`).

## Execution and AST security constraints

Every script is parsed and checked recursively with `macher-agent-secure-ast-p` before evaluation. The following symbols are forbidden anywhere in the AST (both top-level and nested inside `let`, `lambda`, or `progn`):

```
defun  cl-defun  defvar  defcustom  defmacro  defalias  fset  eval  advice-add  setq-default
```

Rules for valid workspace tool scripts:
* Define helper functions locally using `cl-labels` or `let`-bound `lambda` expressions, never `defun` or `cl-defun`.
* Define the tool with `(setq macher-agent-<hyphen-name>-tool (gptel-make-tool ...))` and attach `(put 'macher-agent-<hyphen-name>-tool 'ptc-function (lambda ...))`.
* Never rely on global `setq` state surviving after load: in workspace-override mode, `macher-agent--load-tool-from-source` snapshots and restores top-level `setq` bindings, while `macher-agent-sandbox-evaluate-tool-forms` captures `(put 'macher-agent-<hyphen-name>-tool 'ptc-function ...)` in `macher-agent-sandbox-workspace-tool-overrides` and binds `'ptc-function` around direct `gptel-tool-function` calls.
* Do not use `macher-agent-make-tool` (legacy macro); always use `gptel-make-tool` with `:async t` and `'ptc-function`.

## Tool implementation templates

### 1. Sandbox CLI tool (runs against VFS-hydrated files)

Use `macher-agent-vfs-run-in-sandbox` when a tool runs external build, lint, or test commands over workspace files, because it syncs uncommitted VFS edits into a temporary directory before executing:

```elisp
;;; my_check.el --- Run my check inside the VFS -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)
(require 'gptel)
(require 'macher-agent-core)
(require 'macher-agent-vfs)

(setq macher-agent-my-check-tool
      (gptel-make-tool
       :name "my_check"
       :description "Run my check inside the VFS."
       :category "execution"
       :include nil
       :args '((:name "target"
                :type "string"
                :optional t
                :description "Optional workspace-relative target path."))
       :async t
       :function (lambda (callback &optional target)
                   (let ((thunk (funcall (get 'macher-agent-my-check-tool 'ptc-function)
                                         target)))
                     (funcall thunk callback)))))

(put 'macher-agent-my-check-tool 'ptc-function
     (lambda (&optional target context _root)
       (let* ((ctx-in-target (and (null context)
                                  (macher-agent-valid-context-p target)))
              (raw-target (if ctx-in-target nil target))
              (ctx (or (if ctx-in-target target context)
                       (macher-agent-resolve-context (current-buffer))
                       (current-buffer)))
              (clean-target (if (and (stringp raw-target)
                                     (not (string-empty-p (string-trim raw-target))))
                                (string-trim raw-target)
                              "."))
              (run-fn (if (fboundp 'macher-agent-vfs-run-in-sandbox)
                          #'macher-agent-vfs-run-in-sandbox
                        #'macher-agent-run-in-vfs-sandbox)))
         (lambda (resolve)
           (if (or (file-name-absolute-p clean-target)
                   (string-match-p "\\(^\\|/\\)\\.\\.\\(/\\|$\\)" clean-target))
               (funcall resolve (format "ERROR: Invalid relative target '%s'." clean-target))
             (let ((cmd (format "my-cli check %s </dev/null 2>&1"
                                (shell-quote-argument clean-target))))
               (funcall
                run-fn ctx cmd resolve
                (lambda (code output)
                  (if (/= code 0)
                      (format "ERROR: check failed (exit %d).\n%s" code output)
                    (format "SUCCESS: check passed.\n%s" output))))))))))
```

### 2. Direct process or Emacs-context tool

Use `make-process` (passing an explicit argument list without a shell) when running commands that must target the real workspace root or external network endpoints, or when inspecting `macher-agent-context` / VFS state directly. Wrap `:function` with `macher-agent-with-presentation-context` so `context` is resolved cleanly from the active FSM or persistent buffer context, add a timeout timer (`run-at-time`), clean up temporary buffers, and resolve `callback` exactly once on every branch.

Note on argument types: JSON arrays arrive as Lisp vectors in `gptel` and PTC, so accept `(or (vectorp x) (listp x))`. JSON booleans false may arrive as `nil` or `:json-false`.

## Workflow

1. Inspect the workspace first using `list_directory_in_workspace`, `search_in_workspace`, and `read_file_in_workspace` to check existing `skills/` and `skills/scripts/` files and avoid duplicating existing tools.
2. Write or update the tool script in `skills/scripts/<tool_name>.el` (or `skills/<skill>/scripts/<tool_name>.el` if scoped to a specific skill) using `write_file_in_workspace` or `edit_file_in_workspace`.
3. Validate the script inside `ptc_execution`. You cannot invoke the newly created tool directly by name in `ptc_execution` because `macher-agent-enforce-tool-scope` only permits tools in your own `allowed-tools`. Instead, always run the PTC verification script below to verify reader syntax, balanced parentheses, `macher-agent-secure-ast-p` compliance, and `gptel-make-tool` / `'ptc-function` structure.
4. If the user asked for the tool to be available to a workspace skill, update that skill's `SKILL.md` (`allowed-tools`, and `ptc-primitives` if that skill uses `ptc_execution`) and verify the updated `SKILL.md` as well.

## Mandatory PTC verification script

After every write or edit to a tool file, run this verification script via `ptc_execution` (replacing `TARGET_PATH` and `EXPECTED_NAME`):

```elisp
(let* ((target-path "skills/scripts/my_tool.el")
       (expected-name "my_tool")
       (content (read-file-in-workspace target-path))
       (len (length content))
       (pos 0)
       (forms nil)
       (banned '(defun cl-defun defvar defcustom defmacro defalias fset eval advice-add setq-default))
       (bad-forms nil)
       (check-ast nil)
       (read-err nil)
       (tool-form nil)
       (ptc-put-sym nil))
  (setq check-ast
        (lambda (form)
          (when (consp form)
            (when (memq (car form) banned)
              (setq bad-forms (cons (car form) bad-forms)))
            (when (listp (car form))
              (funcall check-ast (car form)))
            (when (listp (cdr form))
              (funcall check-ast (cdr form))))))
  (condition-case err
      (let ((done nil))
        (while (not done)
          (while (and (< pos len)
                      (string-match-p "\\`[ \t\n\r\f]\\'" (substring content pos (1+ pos))))
            (setq pos (1+ pos)))
          (while (and (< pos len)
                      (string= (substring content pos (1+ pos)) ";"))
            (while (and (< pos len)
                        (not (string= (substring content pos (1+ pos)) "\n")))
              (setq pos (1+ pos)))
            (while (and (< pos len)
                        (string-match-p "\\`[ \t\n\r\f]\\'" (substring content pos (1+ pos))))
              (setq pos (1+ pos))))
          (if (>= pos len)
              (setq done t)
            (let ((pair (read-from-string content pos)))
              (setq forms (cons (car pair) forms))
              (setq pos (cdr pair))))))
    (error (setq read-err (error-message-string err))))
  (setq forms (nreverse forms))
  (dolist (f forms)
    (funcall check-ast f)
    (when (and (consp f) (eq (car f) 'setq) (consp (caddr f))
               (eq (car (caddr f)) 'gptel-make-tool))
      (setq tool-form (caddr f)))
    (when (and (consp f) (eq (car f) 'gptel-make-tool))
      (setq tool-form f))
    (when (and (consp f) (eq (car f) 'put)
               (consp (cadr f)) (eq (car (cadr f)) 'quote)
               (consp (caddr f)) (eq (car (caddr f)) 'quote)
               (eq (cadr (caddr f)) 'ptc-function))
      (setq ptc-put-sym (cadr (cadr f)))))
  (let* ((tool-plist (when tool-form (cdr tool-form)))
         (actual-name (when tool-plist (plist-get tool-plist :name)))
         (has-desc (and tool-plist (stringp (plist-get tool-plist :description))))
         (has-fn (and tool-plist (not (null (plist-get tool-plist :function)))))
         (is-async (and tool-plist (eq (plist-get tool-plist :async) t))))
    (list :file target-path
          :read-err read-err
          :form-count (length forms)
          :bad-ast-forms (nreverse bad-forms)
          :has-gptel-make-tool (not (null tool-form))
          :name-matches (equal actual-name expected-name)
          :actual-name actual-name
          :has-description has-desc
          :has-function has-fn
          :is-async is-async
          :ptc-function-sym ptc-put-sym)))
```

If `:read-err` is non-nil, `:bad-ast-forms` is non-nil, `:has-gptel-make-tool` is `nil`, `:name-matches` is `nil`, or `:ptc-function-sym` is `nil`, fix the file and re-run the verification script until all checks pass.

Remember that only pure/side-effect-free primitives and your declared `ptc-primitives` are available inside `ptc_execution` (for instance `plist-member`, `assoc`, and `string-trim` are not in the PTC primitive table, so stick to `plist-get`, `memq`, `member`, `string-match-p`, `string-prefix-p`, `string-empty-p`, `read-from-string`, and `cl-labels`/lambdas).
