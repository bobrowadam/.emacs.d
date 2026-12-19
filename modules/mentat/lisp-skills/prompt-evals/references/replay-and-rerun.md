# Match evaluation method to the decision under test

Inventory target ref via git ls-tree including scripts and integration tests. Separate
branch-only harnesses, notes and manual coverage. Match each case to observable scored
criterion, not just runner activity. Report gaps before paid runs.

Prefer committed synthetic JSON cases and frozen calls. First call for tool selection and
arguments, no judge. Final call for wording only (final-call.md). Use full replay for
downstream choices (full-replay.md), Harvey for deliverables (harvey.md). Don't block PR on
new harness. Capture every used provider path locally, verify coverage, keep private. Diff
variants built from current prompt. Reproduce baseline before interpreting changes.

For agent-behavior questions (does tool text make it search, iterate, scope), run fresh
child sessions per variant with identical natural prompts that vary only the tool text;
never name the behavior, method or target session, or you measure obedience. Wrap tools to
hide the eval's own transcripts and give agents no answer keys or candidate lists; audit
the transcript for leaks before trusting scores.
