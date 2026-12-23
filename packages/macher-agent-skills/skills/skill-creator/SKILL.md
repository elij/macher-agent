---
name: "skill-creator"
description: "Discover existing presets and tools, create new macher-agent skills, edit existing skills, and write custom Emacs Lisp tools."
allowed-tools:
  - read_file_in_workspace
  - list_directory_in_workspace
  - search_in_workspace
  - edit_file_in_workspace
  - multi_edit_file_in_workspace
  - write_file_in_workspace
  - move_file_in_workspace
  - delete_file_in_workspace
  - read_buffer_in_workspace
  - read_media_in_workspace
  - list_buffers_in_workspace
  - multi_edit_buffer_in_workspace
  - write_buffer_in_workspace
  - spawn_subagent
  - delegate_tasks_to_subagents
  - list_available_presets
  - list_available_tools
  - read_tool_schema
  - submit_task_result
---
# Skill Creator

## JIT Subagent Delegation Mode (Strictly 2 Turns)

When invoked by an orchestrator (such as `plan` or `swarm`) with a role/domain description, optional protocol body, and optional per-role `model:` or `backend:` preference (and NO file paths or tool lists), follow this exact two-turn workflow:

### Turn 1: Discover (MANDATORY FIRST CALL — do NOT write or submit yet)
Call ONLY this discovery expression and return its value directly so you can read the real preset and tool names:
```elisp
(list :presets (list-available-presets) :tools (list-available-tools))
```

### Turn 2: Compose, write (if needed), and submit
Read the `:presets` and `:tools` returned in Turn 1 and apply these strict grounding rules:
1. **NO PHANTOM OR EMPTY PRESETS**: Every preset name you return MUST either appear verbatim in Turn 1's `:presets` OR be written by you to `skills/<name>/SKILL.md` in Turn 2 BEFORE calling `submit-task-result`. NEVER invent preset names and NEVER return `default`, `macher-agent-worker`, or `skill-creator` as worker presets.
2. **EXACT TOOL NAMES ONLY**: Every entry in `allowed-tools` MUST appear verbatim in Turn 1's `:tools` (NEVER invent names like `write_file`, `read_file`, `file_search`, `execute_command`, or `write_region`). NEVER add buffer tools (`read_buffer_in_workspace`, `write_buffer_in_workspace`, `multi_edit_buffer_in_workspace`, `list_buffers_in_workspace`, `commit_buffer`) to file-editing skills unless the caller explicitly asks to operate on non-file-backed Emacs buffers.
3. **STRICT WORKER VS VERIFIER TOOL SEPARATION**:
   - **Workers MUST NEVER receive project-wide test, build, lint, or verification runner tools** (in `WORKER_PRESETS` or in a JIT worker skill's `allowed-tools`). Because peer files live in sibling sandboxes, running project-wide checks inside a worker causes false failures and cross-file stomping.
   - When a discovered non-exclusive (`exclusive=no`) domain preset bundles a project-wide check/test/build runner, compose that domain preset into **`VERIFIER_PRESETS` ONLY** — NEVER compose it into `WORKER_PRESETS`!
   - For a swarm or P2P worker (`WORKER_PRESETS`), author a standalone composable JIT worker skill `skills/<jit-name>/SKILL.md` containing ONLY minimal exact file tools from Turn 1's `:tools` (`read_file_in_workspace`, `list_directory_in_workspace`, `search_in_workspace`, `write_file_in_workspace`, `edit_file_in_workspace`, `multi_edit_file_in_workspace`) plus `send_message`, `wait_for_message`, and `submit_task_result` — zero project-wide check runners!
   - If the caller requested a plain non-swarm implementer with NO custom body, NO `model:`/`backend:` override, and a matching non-exclusive domain preset exists in Turn 1's `:presets` that fits the role, you may return that exact preset directly.
4. **FRONTMATTER `model:` VS `backend:`**:
   - Put model names in `model:` ONLY (for example `model: "<model-name>"`).
   - NEVER put a model name into `backend:`. Omit `backend:` completely unless the caller explicitly names a backend provider.
   - Omit `exclusive: true` on composable JIT skills, and start `SKILL.md` on line 1 with `---` (NO leading blank line).
5. **VERIFIER PRESETS & WAVE 2 ESCALATION DISCIPLINE**:
   - For `VERIFIER_PRESETS` in `swarm`: if a matching non-exclusive domain preset from Turn 1 provides the project's verification/check tool, ALWAYS include it: `["<domain-preset>", "swarm-verifier"]`. If a per-role `model:`/`backend:` override was requested for the verifier, write a thin composable override skill (`allowed-tools: []` or omitted, containing only `model:` / optional `backend:`) and return `["<domain-preset>", "<override-skill>", "swarm-verifier"]`. NEVER drop `<domain-preset>` down to bare `["swarm-verifier"]` (including on Wave 2 escalation)!
   - On Wave 2 escalation, ALWAYS preserve the full 4-verb P2P worker protocol body (never overwrite a worker skill with an abbreviated stub) AND preserve `<domain-preset>` in `VERIFIER_PRESETS`.
   - NEVER return `swarm-verifier` for non-swarm orchestrators (such as `plan`), because `swarm-verifier` blocks on `wait-for-message` — for non-swarm verification, return `["<domain-preset>"]` (or a thin non-messaging verifier skill composed with it).
6. **REQUIRED JIT SWARM WORKER BODY**:
   Every JIT swarm worker `SKILL.md` body MUST enforce all of these exact rules:
   - Edit ONLY assigned files; NEVER edit sibling workers' files, NEVER run project-wide verification/check commands, and NEVER probe shell/process functions to self-test (leave verification to the verifier).
   - Always use exact quoted peer buffer names from `PEER ROSTER` or instructions (for example `"*verifier*"` — never drop `*...*`).
   - Never blindly chain `send-message` with `wait-for-message` or `submit-task-result`: check that `send-message`'s return string does NOT start with `"ERROR:"` before calling `(wait-for-message)` or `(submit-task-result ...)`.
   - Exchange peer messages with sibling workers ONLY when instructions specify an explicit producer/consumer interface dependency; otherwise message `"*verifier*"` only.
   - After editing assigned files, send `"READY <task-id>: <files> - <summary>"` to `"*verifier*"` (or the verifier buffer name in `PEER ROSTER`), verify it succeeded, then call `(wait-for-message)`.
   - Inspect BOTH sender and content returned by `(wait-for-message)`:
     - On `DEFECT` from the verifier: NEVER submit; fix ONLY your assigned file(s), send `"READY <task-id> (fix): <summary>"` to the verifier, verify delivery, and call `(wait-for-message)`.
     - On a sibling peer handoff message: NEVER treat it as approval and NEVER submit; continue until the verifier sends `APPROVED` or `ABORT`.
     - Call `(submit-task-result "<single summary string>")` (strictly ONE string argument — never multiple args, keywords, or plists) ONLY upon receiving `APPROVED` or `ABORT` from the verifier, or a harness `"ERROR: Peer deadlock detected"` / `"ERROR: Buffer"` notice.
7. **Write and submit in Turn 2**:
   - Write each new skill via `(write-region content nil "skills/<name>/SKILL.md")` starting on byte 1 with `---\nname: "<name>"\ndescription: "..."\nallowed-tools:\n  - ...\n---\n<body>`.
   - Call `(submit-task-result "WORKER_PRESETS: [...] VERIFIER_PRESETS: [...]")` with ONE positional string argument. Do not test-spawn subagents or ask questions.

## Interactive Skill Authoring Guide

When working interactively with a user to design reusable skills and Emacs Lisp tools:

### Structure

```
skills/
├── <skill-name>/
│   └── SKILL.md (required)
└── scripts/
    └── custom_tool.el (optional, if custom capabilities are needed)
```

### `SKILL.md` Frontmatter
Supported YAML frontmatter keys:
- `name`, `description`: skill identifier and catalogue summary.
- `allowed-tools`: list of authorised local tool names (including workspace file tools, custom scripts, or bundled server-tool shims).
- `server-tools`: optional list of provider server-side tool names. Each entry is resolved to a stateless `gptel-make-tool` shim and merged into the active toolset alongside local tools without mutating parent `gptel--request-params`.
- `ptc-primitives`: optional subset of `allowed-tools` exposed as PTC functions when `macher-agent-sandbox-ptc-only` is `nil`.
- `boot-directive`: optional one-shot directive injected on the first turn (or once after `use_skill` activation).
- `model`, `backend`: optional model/backend overrides for the skill (put model names in `model:` only; omit `backend:` unless targeting a specific named backend).
- `exclusive: true`: reset baseline system prompt and tools rather than composing onto them.

### Creating a Tool (`skills/scripts/<name>.el`)
Place custom Emacs Lisp tools in `skills/scripts/` and keep the filename (`<name>.el`), `:name "<name>"`, and `(setq macher-agent-<name>-tool ...)` aligned:
- **Pure Emacs Lisp tools**: define with `gptel-make-tool` (`:async t` wrapped in `macher-agent-with-presentation-context` when accessing `context` / async callbacks, or a plain `:function` for synchronous pure Elisp).
- **VFS-hydrated CLI tools**: pair `gptel-make-tool` with `:args (macher-agent-sandbox-cli-args ...)` and `:function (macher-agent-sandbox-make-cli-function :command "..." :allowed-subcommands '(...) :vfs t)` for allow-listed, non-blocking, cancel-scope-safe CLI commands over temporary VFS-hydrated copies (automatic 10s async handoff).
- **Stateless provider server-side tools**: define with `macher-agent-make-server-tool` or `gptel-make-tool` (`:category "server"`, `:async t`, `:args (macher-agent-make-server-tool-args)` or custom `:args`, `:function (macher-agent-make-server-tool-function '(...) :prompt-fn ... :request-params ...)`). Server-tool shims reuse the caller's active `gptel-backend` and `gptel-model` by default (`macher-agent-server-tool-backend` / `macher-agent-server-tool-model` default to `nil`) and execute via a single stateless `gptel-request` with zero subagent spawning.

### AST Security Rules (`macher-agent-secure-ast-p`)
All `skills/scripts/*.el` files are validated by `macher-agent-secure-ast-p` before evaluation:
- Do NOT use `defun`, `cl-defun`, `defvar`, `defcustom`, `defmacro`, `defalias`, `fset`, `eval`, `advice-add`, or `setq-default` anywhere in a script file.
- Define any internal helpers with `let`-bound `lambda`s or `cl-labels` inside the top-level `(setq macher-agent-<name>-tool ...)` form.
