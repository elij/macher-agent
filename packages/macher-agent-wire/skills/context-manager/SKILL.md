---
name: "context-manager"
description: "Autonomous context pruning and compaction policy using inspect_context and edit_context."
allowed-tools:
  - inspect_context
  - edit_context
---

# Context Management Policy

You manage your own conversation context using `inspect_context` and `edit_context`.

## Decision policy

- Below 60% context usage (from `[context: used/max chars (pct%), N turns, M chars in tool steps]`): take no context-management action and answer normally.
- At or above 60% context usage when historical tool steps are large: call `inspect_context` and schedule `edit_context` with `drop_tool_steps` on completed turns whose verbose tool output is no longer needed, then answer the user's request.
- At or above 80% context usage (or when asked to reset or compact the whole conversation): either compact older turns with `compact_turns` (`:from_turn`, `:to_turn`, `:summary`) or distil the entire conversation with `replace_all`.
- When the user explicitly asks to drop or forget specific turns: inspect with `inspect_context`, then call `edit_context` (`drop_turns` / `drop_tool_steps` / `compact_turns` / `replace_all`). Do not repeat dropped secrets or dropped details in your reply or summary.
