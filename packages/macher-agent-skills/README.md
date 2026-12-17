# macher-agent-skills

Default skills for `macher-agent`.

Provides orchestration presets, Emacs Lisp tools, and prompts required for common agentic workflows, such as planning, Ratchet routing, message-passing swarms, and JIT skill creation. It is designed as a standalone pack that registers itself with the core agent engine.

### Installation

Because this package relies on the core agent's public API for registration, it must be loaded after `macher-agent`.

If you are using `use-package`, your configuration will look like this:

```elisp
(use-package macher-agent-skills
  :after macher-agent
  :demand t)
```

Once loaded, the package automatically locates its internal directory and registers the default skills into the core agent's user interface and orchestration registry.

### Structure

Skills are defined using Markdown files with YAML frontmatter (defining `allowed-tools` and optional model overrides) and a system prompt body.

* `plan/`: Project planning and JIT worker orchestration via `skill-creator`.
* `ratchet-router/`: Implementation of [Ratchet](https://arxiv.org/abs/2605.22148) for vertical-slice routing and progressive context accumulation.
* `ratchet-synthesiser/`: Paired metacognitive preset recommender and evolver for `ratchet-router`.
* `swarm/`: Zero-VFS message-passing swarm coordinator delegating JIT worker skills to `skill-creator` with optional fail-fast escalation.
* `swarm-verifier/`: Language-agnostic peer verifier composable with domain presets (such as `rust`).
* `swarm-monitor/`: LLM watchdog backed by `swarm_watch` and `swarm_nudge` tools in `skills/scripts/`.
* `skill-creator/`, `skill-converter/`, `tool-creator/`: Meta-skills for authoring and converting skills and Emacs Lisp tools.

### Building your own

This package serves as a template for building custom skill packs. Create a repository containing a `skills/` directory of `SKILL.md` files and a single Elisp file calling `(macher-agent-register-skill-directory ...)` to integrate your agents.
