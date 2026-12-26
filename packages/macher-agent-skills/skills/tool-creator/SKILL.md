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

## Execution, sandbox constraints, and trust boundaries

By default, workspace-local tool scripts execute inside the PTC sandbox interpreter (`macher-agent-sandbox-evaluate-tool-forms`) with a strict allowlist of pure Emacs Lisp primitives, standard side-effect-free macros (`when`, `unless`, `dolist`, `push`, `when-let*`, `ignore-errors`, `pcase`, `cl-labels`, `with-temp-buffer`, etc.), the bridged `macher-agent-with-presentation-context` macro, and scoped capability constructors:
- `gptel-make-tool`
- `macher-agent-with-presentation-context` (binds `callback` and `context`, routes errors to `callback`, and truncates string returns while keeping body execution inside the PTC sandbox)
- `macher-agent-sandbox-make-cli-function`, `macher-agent-sandbox-cli-args`, `macher-agent-sandbox-run-cli` (only `:workdir :vfs` or `:workdir :empty` permitted; `:workdir :workspace`, `:before-run-fn`, `:preflight-fn`, and `:on-push` are rejected)
- `macher-agent-make-server-tool-function`, `macher-agent-make-server-tool-args`
- Scoped `put` / `get` (for `'ptc-function` / `'command-fn` only, stored privately per tool)
- Allow-listed no-op `require` (only `'cl-lib`, `'subr-x`, `'seq`, `'gptel`, `'macher-agent-core`, `'macher-agent-tools`, `'macher-agent-sandbox`)

Forbidden in sandboxed workspace scripts (at load time and runtime):
- Top-level definitions and load-time hooks (forbidden in **all** tool scripts, including trusted ones, by `macher-agent-secure-ast-p`): `defun`, `cl-defun`, `defvar`, `defcustom`, `defconst`, `defmacro`, `cl-defmacro`, `defalias`, `fset`, `eval`, `advice-add`, `setq-default`, `eval-when-compile`, `eval-and-compile`, `load`, `autoload`.
- Arbitrary host side-effects (forbidden in sandboxed workspace scripts): `make-process`, `call-process`, `shell-command`, raw file writes/deletes, unapproved `require`, host symbol introspection (`symbol-function`, `symbol-value`, `symbol-plist`), or live Emacs buffer/UI manipulation (`get-buffer`, `with-current-buffer`, `comint-*`, `run-at-time`).

### Host-privileged tools (trusted workspaces vs user skill directories)

If the user explicitly asks for a tool that requires host Emacs capabilities beyond the PTC sandbox — such as live Emacs buffer/`comint` interaction, direct `make-process` calls, loopback IPC, host filesystem state outside the VFS, `:workdir :workspace`, `:before-run-fn`, or `:preflight-fn` — do **not** try to work around the sandbox. Instead:
1. Keep the script compliant with `macher-agent-secure-ast-p` (no top-level `defun`/`defvar`/`defmacro`/`eval`; use `cl-labels` / `let`-bound lambdas inside `(setq macher-agent-<name>-tool ...)`).
2. Inform the user that host-privileged workspace scripts only execute as trusted Emacs Lisp when **both** of the following hold:
   - The workspace directory is explicitly trusted in the user's init file via `macher-agent-trusted-workspaces` (or Emacs 30's `trusted-content`, excluding `:all`) — or the script is installed under a directory in `macher-agent-skill-directories` for global availability.
   - The script is **clean on disk** (flushed/applied from VFS). Uncommitted VFS-staged edits inside a trusted workspace remain sandboxed in PTC until reviewed and flushed to disk, so newly created or edited host-privileged scripts will not run host operations until the user flushes them.

Rules for valid workspace tool scripts:
* Define helper functions locally using `cl-labels` or `let`-bound `lambda` expressions, never `defun` or `cl-defun`.
* Define the tool with `(setq macher-agent-<hyphen-name>-tool (gptel-make-tool ...))`. For CLI tools, pass `(macher-agent-sandbox-make-cli-function ...)` directly as `:function` (no `'ptc-function` boilerplate needed).
* If attaching a custom `'ptc-function`, use `(put 'macher-agent-<hyphen-name>-tool 'ptc-function (lambda ...))` — in sandboxed workspaces it is captured privately in `macher-agent-sandbox-workspace-tool-overrides` without mutating global symbol plists.
* Do not use `macher-agent-make-tool` (legacy macro); always use `gptel-make-tool`.

## Tool implementation templates

### 1. Allow-listed CLI tool (preferred)

Use `macher-agent-sandbox-make-cli-function` with `:workdir :vfs` (default, runs against uncommitted VFS edits in a temporary copy) or `:workdir :empty` (runs in a disposable empty temp directory for stateless queries that do not read project files). Both enforce cancel scopes and automatically hand off to background push after 10 seconds without polling:

```elisp
;;; my_check.el --- Run my check inside the VFS -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'gptel)
(require 'macher-agent-sandbox)

(setq macher-agent-my-check-tool
      (gptel-make-tool
       :name "my_check"
       :description "Run allow-listed my-cli subcommands against the hydrated VFS."
       :category "execution"
       :include nil
       :args (macher-agent-sandbox-cli-args
              :subcommand-desc "Permitted subcommand: check, test, lint."
              :stdin nil)
       :async t
       :function (macher-agent-sandbox-make-cli-function
                  :command "my-cli"
                  :allowed-subcommands '("check" "test" "lint")
                  :workdir :vfs
                  :validate-fn (lambda (_sub arg-list)
                                 (when (cl-some (lambda (a) (string-prefix-p "--watch" a))
                                                arg-list)
                                   "Long-lived '--watch' mode is not permitted.")))))
```

### 2. Custom async CLI or pure-Elisp workspace tool

For custom argument shapes around `macher-agent-sandbox-run-cli` (or custom pure-Elisp tools), wrap `:function` with `macher-agent-with-presentation-context` (which binds `callback` and `context`, catches errors, and truncates strings) and pass `:workdir :vfs` or `:workdir :empty` — return `nil` when completing `callback` asynchronously:

```elisp
;;; custom_check.el --- Run custom check inside the VFS -*- lexical-binding: t; -*-

(require 'subr-x)
(require 'gptel)
(require 'macher-agent-tools)
(require 'macher-agent-sandbox)

(setq macher-agent-custom-check-tool
      (gptel-make-tool
       :name "custom_check"
       :description "Run custom check against a workspace-relative target in the VFS."
       :category "execution"
       :include nil
       :args '((:name "target"
                :type "string"
                :optional t
                :description "Optional workspace-relative target path."))
       :async t
       :function (macher-agent-with-presentation-context (&optional target)
                   (let ((clean-target
                          (if (and (stringp target)
                                   (not (string-empty-p (string-trim target))))
                              (string-trim target)
                            ".")))
                     (if (or (file-name-absolute-p clean-target)
                             (string-match-p "\\(^\\|/\\)\\.\\.\\(/\\|$\\)" clean-target))
                         (format "ERROR: Invalid relative target '%s'." clean-target)
                       (macher-agent-sandbox-run-cli
                        (list "my-cli" "check" clean-target)
                        callback
                        :context context
                        :workdir :vfs
                        :format-fn (lambda (code output)
                                     (if (/= code 0)
                                         (format "ERROR: check failed (exit %d).\n%s" code output)
                                       (format "SUCCESS: check passed.\n%s" output))))
                       nil)))))
```

Note on argument types: JSON arrays arrive as Lisp vectors in `gptel` and PTC, so accept `(or (vectorp x) (listp x))`. JSON booleans false may arrive as `nil` or `:json-false`.

## Workflow

1. Inspect the workspace first using `list_directory_in_workspace`, `search_in_workspace`, and `read_file_in_workspace` to check existing `skills/` and `skills/scripts/` files and avoid duplicating existing tools.
2. Write or update the tool script in `skills/scripts/<tool_name>.el` (or `skills/<skill>/scripts/<tool_name>.el` if scoped to a specific skill) using `write_file_in_workspace` or `edit_file_in_workspace`.
3. Validate the script inside `ptc_execution`. You cannot invoke the newly created tool directly by name in `ptc_execution` because `macher-agent-enforce-tool-scope` only permits tools in your own `allowed-tools`. Instead, run the PTC verification script below to verify reader syntax, balanced parentheses, sandbox compliance, and `gptel-make-tool` structure.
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
       (banned '(defun cl-defun defvar defcustom defconst defmacro cl-defmacro
                 defalias fset eval advice-add setq-default eval-when-compile
                 eval-and-compile load autoload make-process call-process))
       (bad-forms nil)
       (check-ast nil)
       (read-err nil)
       (tool-form nil))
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
      (setq tool-form f)))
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
          :is-async is-async)))
```

If `:read-err` is non-nil, `:bad-ast-forms` is non-nil, `:has-gptel-make-tool` is `nil`, `:name-matches` is `nil`, `:has-description` is `nil`, or `:has-function` is `nil`, fix the file and re-run the verification script until all checks pass. (For an explicitly requested host-privileged tool destined for a trusted workspace on disk or a user `macher-agent-skill-directories` folder, `make-process` / `call-process` are expected in the flushed file, whereas top-level `defun`/`defvar`/`defmacro`/`eval` remain strictly forbidden everywhere.)

Remember that only pure/side-effect-free primitives and your declared `ptc-primitives` are available inside `ptc_execution` (for instance `plist-member`, `assoc`, and `string-trim` are not in the PTC primitive table, so stick to `plist-get`, `memq`, `member`, `string-match-p`, `string-prefix-p`, `string-empty-p`, `read-from-string`, and `cl-labels`/lambdas).
