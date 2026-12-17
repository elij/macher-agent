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

When invoked by an orchestrator (such as `plan` or `swarm`) with a role/domain description, optional protocol body, and optional model preference (and NO file paths or tool lists), follow this exact two-turn workflow:

### Turn 1: Discover (MANDATORY FIRST CALL — do NOT write or submit yet)
Call ONLY this discovery expression and return its value directly so you can read the real preset and tool names:
```elisp
(list :presets (list-available-presets) :tools (list-available-tools))
```

### Turn 2: Compose, write (if needed), and submit
Read the `:presets` and `:tools` returned in Turn 1 and apply these strict grounding rules:
1. **NO PHANTOM OR EMPTY PRESETS**: Every preset name you return MUST either appear verbatim in Turn 1's `:presets` OR be written by you to `skills/<name>/SKILL.md` in Turn 2 BEFORE calling `submit-task-result`. NEVER invent preset names and NEVER return `default`, `macher-agent-worker`, or `skill-creator` as worker presets.
2. **EXACT TOOL NAMES ONLY**: Every entry in `allowed-tools` MUST appear verbatim in Turn 1's `:tools` (NEVER invent names like `write_file`, `read_file`, `file_search`, `execute_command`, or `write_region`). NEVER add buffer tools (`read_buffer_in_workspace`, `write_buffer_in_workspace`, `multi_edit_buffer_in_workspace`, `list_buffers_in_workspace`, `commit_buffer`) to coding or file-editing skills unless the caller explicitly asks to operate on non-file-backed Emacs buffers.
3. **COMPOSE EXISTING DOMAIN PRESETS**:
   - Look in Turn 1's `:presets` for a non-exclusive (`exclusive=no`) domain preset whose description/tools match the requested language or toolchain.
   - If the caller requested peer-to-peer messaging (`send_message` / `wait_for_message`), a swarm worker, OR a custom body / model preference: write ONE thin composable JIT skill `skills/<jit-name>/SKILL.md` (starting on line 1 with `---`, NO leading blank line; omit `exclusive: true`; omit `model:` unless caller requested one). Put ONLY the required exact tool names from Turn 1's `:tools` into `allowed-tools` (for peer-messaging or swarm workers: `send_message`, `wait_for_message`, `submit_task_result`, omitting tools already supplied by a composed domain preset; if no domain preset exists and file access is needed, add the minimal exact file tools from Turn 1's `:tools`).
   - If the caller requested a plain implementer with NO custom body and NO model preference AND a matching non-exclusive domain preset exists in Turn 1's `:presets`, return that exact preset name directly without writing a redundant file.
   - If the caller requested a **swarm** verifier (`VERIFIER_PRESETS` for `swarm`): if a matching non-exclusive domain preset from Turn 1 provides the project's test tool, return `["<domain-preset>", "swarm-verifier"]`; otherwise `["swarm-verifier"]`. NEVER return `swarm-verifier` for non-swarm orchestrators (such as `plan`), because `swarm-verifier` blocks on `wait-for-message` — for non-swarm verification, return `["<domain-preset>"]` (or a thin non-messaging tester skill composed with it).
4. **Write and submit in Turn 2**:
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

### Creating a Tool

Place custom Emacs Lisp tools in `skills/scripts/`. Use `macher-agent-make-tool` or `macher-agent-sandbox-make-cli-function` for commands that need VFS hydration, or `gptel-make-tool` for pure Emacs logic.
