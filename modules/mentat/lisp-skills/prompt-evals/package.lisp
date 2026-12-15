(defpackage #:prompt-evals
  (:use #:cl)
  (:documentation "Measure how a system prompt change affects an agent's replies.

For Mentat transcript analysis, use references/follow-along.md.
For the research web app, start with small manual iterations locally.
Pick one behavior,
predict the result and test before proposing the smallest justified change.
A change to a prompt, model or reasoning effort is a direction decision,
even locally for Bob to try: propose it with the evidence and wait for his
go-ahead before editing, since he decides what he tests next.
Propose slow or paid evaluations only once hand-testing feels good to Bob.
Compare the same cases and settings against main and the previous step.
For brevity, prefer clearer answers below main's length, not the shortest.
A final-request rerun tests wording only. Test tool selection in a live
chat or full replay; a supplied result skips the decision to call the tool.

Use synthetic test chats and documents, never upload customer data. Save
rendered prompts owner-only.

Commit passing iterations locally without pushing. When eval harness
code goes into a PR, add no *_test.py files for it: Bob does not want eval
code running in CI, and research-py CI runs every *_test.py. Have the
harness validate case files when it loads them instead.

Keep captured requests in the owner-only replay directory; they hold
customer documents and chats. Keep cleanup that should not change
behavior in a separate commit from edits meant to change it, so each
can be measured against its own baseline. Keep related changes in one PR to avoid repeated
reviews and evals. Ask before splitting independent changes. Test each
step, prompt first. After a reset, upload ~/Documents/bradwell-test-docs/
(rebuild from SOURCES.md) to the test Vault. Read tool args from
message_parts in local Postgres. Once ready, run the same eval set on
each step. Give reviewers the hand-test and eval evidence. Separate
checks of behavior the change could affect from general product checks
by tracing which step each test exercises. A dropped instruction is a
case to check, not proof of a regression. Report the observed outcome
separately from whether the prompt change caused it.

When trimming tool definitions,
keep only what a frontier model cannot infer from a tool's name,
parameters and results: behavior it could not guess, routing between
overlapping tools, and rules from past failures. Drop implementation
detail and how-to the model would work out itself.
When Bob settles on a variant as the new default, follow
references/promoting-a-variant.md to replace the prompt and remove the
local-only switch, and after deploy to check production answers.

Read the applicable references before each stage:
- Hand tests and acceptance: references/manual-iteration.md. Check the
  stored parts in order, not just the visible answer.
- Setting up variants, reminders, Regenerate or synthetic chats:
  references/local-variant-switch.md. For test files, reseeding, redline
  or typo fixtures and seeded-memory safety checks, read
  references/test-documents.md.
- Observing Bob's chats, comparing turns or tracing latency and errors:
  references/follow-along.md.
- Checking existing eval coverage, capture, reruns, full replay, judging
  or Harvey Labs: references/replay-and-rerun.md. For comparisons, verify
  baseline reproduction and run each variant at least twice per case.
- Tool formatting, persistence, forced errors and instrumentation:
  references/tool-output-diagnosis.md.
- Length, modes, reminders, research or closing offers: consult prior
  evidence in references/prompt-behavior-findings.md. Check effective
  model settings before attributing differences to wording."))
