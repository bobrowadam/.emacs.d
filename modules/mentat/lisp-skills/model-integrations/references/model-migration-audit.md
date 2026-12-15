# Auditing a new model generation's prompting or migration guide

Use this when Bob asks how a vendor's guide for a new model (prompting
patterns, breaking API changes) applies to Bradwell's LLM integrations.
The deliverable is research: findings per guide section, not edits.

## Procedure

1. Read the guide copy Bob points to, then fetch the linked migration
   guide with `(web:fetch url)` and `(web:outline url)`; read the
   "Breaking changes" and per-starting-model checklist sections by
   offset with `web:page-text`. A guide copy usually summarizes the
   breaking changes only by link, so don't infer them from code comments.
2. Inventory which call paths actually use the model, by default and by
   override, before judging any section. Settings defaults, explicit
   `create_adapter(model ...)` calls and services that hard-code a model
   ID all matter; the picker's Auto choice often decides most traffic.
   Separate streaming agent loops from one-shot completion calls: they
   build thinking, `max_tokens` and `stop_reason` handling differently.
3. Map each guide section to the code path it touches. Check, per path:
   - thinking shape and effort, and whether effort changes mid-session
     (cache invalidation);
   - `max_tokens` on every path where thinking is now mandatory, since
     thinking counts against it; small limits on JSON-returning
     completions are the usual casualty;
   - forced `tool_choice`, prefill and sampling parameters;
   - append-only history: any mid-turn edit to `system` or `tools`
     (retry instructions, budget-expired tool lists) drops thinking;
   - `stop_reason` values the code ignores, especially `refusal`;
   - how inter-tool narration reaches users: web UI reasoning parts
     versus channels that concatenate only text parts;
   - injection boundaries for pasted or forwarded content per surface.
4. Measure before recommending. research-service logs
   `anthropic_generation_finished` once per streamed Anthropic call with
   attributes.model and attributes.stop_reason (and output_tokens): a
   `STATS COUNT(*) BY attributes.model, attributes.stop_reason` over 7 and
   30 days in prod sizes refusals and `max_tokens` cutoffs. One-shot
   completion calls don't log there, so state that gap instead of
   reporting zero.
5. Check platform availability for any beta the guide recommends
   (server-side fallback, display modes, turn-scoped system messages):
   Bradwell calls Claude through Bedrock, and several betas exist only on
   the Claude API or Google Cloud.

## Report shape

- Lead with which integrations use the model and whether the breaking
  changes are already met, then findings in priority order.
- Per finding: what Bradwell does today with file links, whether the
  guide suggests a change, benefit and risk.
- Mark guide advice that conflicts with deliberate product design (for
  example broad mailbox exploration against scoped-search rules) as not
  recommended rather than as a gap.
- Validate any prompt change with prompt-evals and behavior-based tests,
  never wording assertions.
