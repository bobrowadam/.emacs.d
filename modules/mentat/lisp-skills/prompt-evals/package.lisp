(defpackage #:prompt-evals
  (:use #:cl)
  (:documentation "Measure how a system prompt change affects an agent's replies.

Start with small manual iterations in the local web app. Pick one behavior,
predict the result and test before proposing the smallest justified change.
Propose slow or paid evaluations only once hand-testing feels good to Bob.
Compare against the unchanged baseline with the same cases and settings.
A final-request rerun tests only the last answer's wording; changes to tool
guidance, search or tool selection require full replays.

Use synthetic test chats and documents, never upload customer data. Save
rendered prompts owner-only.

After an
iteration passes, commit the experiment state as a local
checkpoint, without pushing, before starting the next one.

Keep captured requests in the owner-only replay directory; they hold
customer documents and chats. Keep cleanup that should not change
behavior in a separate commit from edits meant to change it, so each
can be measured against its own baseline. Bob ships a series of
behavior changes, such as a new prompt, tool-format fixes, a trimmed
tool schema and a new subagent, as one PR, because each separate PR
costs its own review and eval runs; he may still split an
independent change, such as a tool-schema trim, into its own PR, so
ask rather than assume. Land them in order, prompt
first, hand-testing each (upload ~/Documents/bradwell-test-docs/, whose
SOURCES.md rebuilds it, to the test account's Vault after a local reset,
and read each chat's tool args from message_parts in the local Postgres
pod); once quality feels right, run the same eval
set over the steps, so each effect shows. When trimming tool definitions,
keep only what a frontier model cannot infer from a tool's name,
parameters and results: behavior it could not guess, routing between
overlapping tools, and rules from past failures. Drop implementation
detail and how-to the model would work out itself.
When Bob settles on a variant as the new default, follow
references/promoting-a-variant.md to replace the prompt and remove the
local-only switch.

Read the applicable references before each stage:
- Hand tests and acceptance: references/manual-iteration.md. Check the
  stored parts in order, not just the visible answer.
- Setting up variants, reminders, Regenerate or synthetic chats:
  references/local-variant-switch.md. For test files and reseeding, read
  references/test-documents.md.
- Observing Bob's chats, comparing turns or tracing latency and errors:
  references/follow-along.md.
- Automated capture, reruns, full replay, judging or the Harvey Labs
  document eval: references/replay-and-rerun.md. Verify baseline reproduction and run
  each variant at least twice per case.
- Tool formatting, persistence, forced errors and instrumentation:
  references/tool-output-diagnosis.md.
- Length, modes, reminders, research or closing offers: consult prior
  evidence in references/prompt-behavior-findings.md. Check effective
  model settings before attributing differences to wording."))
