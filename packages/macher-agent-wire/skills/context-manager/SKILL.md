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

- Below 60% context usage (from `[context: used/window tokens (pct%), N turns, M chars in tool steps]`): take no context-management action and answer normally. When a signal is marked `[stale after edit]` or `awaiting API token usage`, wait for the next API token report before triggering further compaction.
- At or above 60% context usage when historical or active tool steps are large: call `inspect_context` and schedule `edit_context` with `drop_tool_steps` on completed turns whose verbose tool output is no longer needed (and/or `drop_current_tool_steps: true` to drop the current turn's tool trace on completion), then answer the user's request. Partial edits are best-effort, tolerate untouched standalone gap spans, and safely prune tool-only turns by inserting a compact placeholder—prefer partial pruning or `compact_turns` over `replace_all` whenever possible.
- At or above 80% context usage (or when asked to reset or compact the whole conversation): either compact older turns with `compact_turns` (`:from_turn`, `:to_turn`, `:summary`, which automatically sweeps any interleaved gap spans) or distil the entire conversation with `replace_all`.
- When the user explicitly asks to drop or forget specific turns (or standalone gap spans reported as `gap:N` by `inspect_context`): inspect with `inspect_context`, then call `edit_context` (`drop_turns` / `drop_tool_steps` / `drop_current_tool_steps` / `compact_turns` / `replace_all`). Do not repeat dropped secrets or dropped details in your reply or summary.
