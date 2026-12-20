# macher-agent

https://github.com/user-attachments/assets/35908782-ee2b-4243-8b93-ad8381cfee5c

`macher-agent` turns `gptel` and `macher` into a multi-agent workspace inside Emacs. It adds parallel subagents, higher prompt-cache (KV) hit rates across turns, safe staged edits with diff review, long-term conversation memory, Markdown skills, and scheduled/hook triggers — all inside standard Emacs buffers.

## Installation

Prerequisites: Emacs 30.1+, [`gptel`](https://github.com/karthink/gptel) 0.9.9.6+, and `git` (plus [`macher`](https://github.com/kmontag/macher) 0.5.2+, `rsync`, and optionally `rg` when using the workspace VFS and bundled skills).

Run once interactively (for example in `*scratch*`) to install or update all six packages from `main`:

```elisp
(let ((url "https://github.com/elij/macher-agent.git")
      (branch "main")
      (pkgs '("macher-agent"
              "macher-agent-wire"
              "macher-agent-zero-mem"
              "macher-agent-sandbox"
              "macher-agent-vfs"
              "macher-agent-skills")))
  (cl-letf (((symbol-function 'yes-or-no-p)
             (lambda (prompt)
               (if (string-prefix-p "Overwrite previous checkout for package " prompt)
                   t
                 (y-or-n-p prompt)))))
    (dolist (pkg pkgs)
      (package-vc-install
       (cons (intern pkg)
             (list :url url
                   :lisp-dir (format "packages/%s" pkg)
                   :branch branch))))))
```

Then enable it in your init file (after `(macher-install)` and `(macher-enable)`):

```elisp
(require 'macher-agent)
(require 'macher-agent-wire)
(require 'macher-agent-zero-mem)
(require 'macher-agent-sandbox)
(require 'macher-agent-vfs)
(require 'macher-agent-skills)

(setq gptel-include-tool-results nil          ; hide tool noise in chat while preserving KV cache hits
      macher-agent-sandbox-ptc-only t         ; optional: batch multi-step tool calls in one turn
      macher-agent-vfs-elisp-shims-mode t)    ; optional: file tools as Elisp shims (requires ptc-only t)

(macher-agent-install)
(macher-agent-initialize-skills)

(add-hook 'gptel-mode-hook
          (lambda ()
            (if gptel-mode
                (macher-agent-mode 1)
              (macher-agent-mode -1))))
```

All packages beyond `macher-agent` are optional. See [Installation and Configuration](https://github.com/elij/macher-agent/wiki/Installation-and-Configuration) for selective installs, `use-package` setup, non-Git directory options, and all settings.

## Quickstart

1. Open a `gptel` chat inside a Git project and invoke a bundled workflow:

```markdown
@plan Add unit tests for auth.el and verify they pass
```

```markdown
@swarm Refactor the parser across lexer.rs and ast.rs and verify with cargo test
```

Long-running subagents and checks run in the background without blocking Emacs — the header-line shows when a turn is waiting, and the reply streams into your chat automatically when they finish.

2. When a turn finishes with staged workspace edits, the `diff-mode` patch buffer opens automatically — switch into it, review the changes, and apply them to disk (call `M-x macher-agent-vfs-diff-review` only if you closed the diff buffer or want to preview edits mid-turn):

```elisp
;; From inside the opened diff buffer:
M-x macher-agent-vfs-apply-patch
```

3. Compact a long conversation into a saveable summary (undoable with `C-/`) or branch it into a new chat buffer:

```markdown
@compact
```

```elisp
M-x macher-agent-branch-chat
```

## Skills and automation

Add reusable agent personas and one-shot commands as Markdown files (`skills/<name>/SKILL.md` or `commands/<name>.md`) in `macher-agent-skill-directories`:

```markdown
---
name: "reviewer"
description: "Focused read-only code reviewer."
allowed-tools:
  - read_file_in_workspace
  - search_in_workspace
---
Review the requested files for correctness bugs, edge cases, and missing tests.
```

Bundled workflows include `@plan`, `@swarm`, `@compact`, `context-manager` (mid-session pruning), `@ratchet-router`, `@skill-creator`, and `@tool-creator`.

You can also wake any chat buffer automatically on schedules or Emacs hooks:

```elisp
(macher-agent-schedule-trigger 'morning-review "*agent*" "Review open TODOs" "09:00" :repeat 86400)
(macher-agent-attach-hook-trigger 'compilation-finish-functions "*agent*"
                                  (lambda (_buf status) (format "Build finished: %s" status)))
```

## Everyday commands

| Command | Purpose |
| --- | --- |
| `M-x macher-agent-vfs-diff-review` | Reopen or preview staged file and buffer diffs |
| `M-x macher-agent-vfs-apply-patch` | Apply the reviewed patch to disk (from inside the diff buffer) |
| `M-x macher-agent-clear-context` | Discard staged edits and reset to disk |
| `M-x macher-agent-vfs-add-buffer-to-scope` | Allow agents to read and edit an open Emacs buffer |
| `M-x macher-agent-use-skill` | Switch the current buffer's active skill |
| `M-x macher-agent-initialize-skills` | Reload skills, commands, and custom tool scripts |
| `M-x macher-agent-branch-chat` | Clone the current chat, staged edits, and history into a new buffer |
| `M-x macher-agent-list-triggers` | List active scheduled and hook triggers |

## Capabilities and further reading

- **Higher KV cache hit rates across turns**: Default `gptel` re-parses your chat buffer on each request, which shifts the serialised transcript and breaks provider prompt caching. `macher-agent` keeps multi-turn prompt prefixes stable for better cache hits and lower latency/cost, while letting you hide tool clutter in chat, prune noisy tool outputs mid-session without altering your visible buffer, or compact the whole session cleanly with `@compact`.
- **Long-term memory past the context window**: Automatically recalls relevant earlier turns once a long conversation rolls beyond the model's context limit, and lets subagents look up context from their parent chat.
- **Safe staged edits & project checks**: Agents stage file and authorised Emacs buffer edits in memory and can run project build, test, and search tools (`cargo`, `make`, `uv`, `deno`, `rg`, etc.) against those staged changes before anything touches disk.
- **Multi-agent workflows & faster tool use**: Run parallel subagents, coordinated swarms with verification, agent-to-agent messaging, fire-and-forget background workers, and single-turn scripted tool batches without freezing Emacs.

| Wiki page | Contents |
| --- | --- |
| [Installation and Configuration](https://github.com/elij/macher-agent/wiki/Installation-and-Configuration) | Optional package matrix, `use-package` setup, all settings, model `:context-window`, and Claude Code mapping |
| [VFS, Context, and Memory](https://github.com/elij/macher-agent/wiki/VFS-Context-and-Memory) | Staged diffs and conflicts, buffer scoping, KV-cache history, mid-session pruning, `@compact`, and long-term recall |
| [Skills and Custom Tools](https://github.com/elij/macher-agent/wiki/Skills-and-Custom-Tools) | Authoring `SKILL.md` and custom CLI tools, bundled skills, dynamic skill switching, and remote-tool skills |
| [Subagents and Orchestration](https://github.com/elij/macher-agent/wiki/Subagents-and-Orchestration) | Delegation patterns, `@swarm`, fire-and-forget workers, peer messaging, persistent bots, and handoffs |
| [PTC and Advanced Workflows](https://github.com/elij/macher-agent/wiki/PTC-and-Advanced-Workflows) | Scripted multi-step tool use, Elisp file shims, recursive swarms, graph workflows, and LLM-as-a-judge evals |
| [Triggers, UI, and Lifecycle](https://github.com/elij/macher-agent/wiki/Triggers-UI-and-Lifecycle) | Scheduled and hook triggers, agent-scheduled follow-ups, subagent pop-ups, inline LaTeX, and branching |
| [Architecture and Extending](https://github.com/elij/macher-agent/wiki/Architecture-and-Extending) | `gptel`/`macher` integration, pipeline extensions, lifecycle hooks, and harness issue logging |

## References

For research inspirations (Ratchet, Beyond a Million Tokens / Zero-Mem, AI Agent Book, A2A Protocol) and memory benchmarks, see [References and Benchmarks](https://github.com/elij/macher-agent/wiki/References-and-Benchmarks) in the Wiki.
