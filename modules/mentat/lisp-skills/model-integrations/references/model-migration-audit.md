# Audit a model generation's migration guide

Research only: findings per guide section, no edits.

1. Read Bob's copy, then fetch the linked migration guide's breaking changes and checklists
with web:outline and web:page-text.
2. Inventory call paths using the model: settings defaults, create_adapter overrides,
hard-coded IDs, picker Auto. Separate streaming loops from one-shot completions.
3. Per path check thinking shape and effort changes, max_tokens with mandatory thinking,
forced tool_choice, prefill and sampling, mid-turn system or tools edits, ignored stop_reason
values (refusal), how narration reaches each channel, and injection boundaries.
4. Measure first: research-service anthropic_generation_finished grouped by model and
stop_reason over 7 and 30 days in prod. One-shot calls don't log there; say so.
5. Check betas against Bedrock availability.

Report which integrations use the model and whether breaking changes are met, then
prioritized findings with file links, benefit and risk. Mark advice conflicting with
deliberate design as not recommended. Validate prompt changes with prompt-evals.
