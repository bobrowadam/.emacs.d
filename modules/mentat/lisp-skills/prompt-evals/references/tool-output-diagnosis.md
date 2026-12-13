Fix a tool's
format at its source rather than with prompt words, which every
turn pays for: log the tool's raw provider output temporarily,
find where the code renders it, fix that with a test, and remove
the log. Grep every caller of the function you change, since a
shared renderer can also rewrite replayed history, and replace only
a span that is exactly the provider's markup, not one that merely
contains it: a span covering the claim too would delete claim text.
Such a fix and the tool description serve every prompt variant, so
keep them in their own commit, but on the same branch.
A rule only that tool's turns need, such as copying its
titled links, belongs in its description or result: the model sees
it only when the tool is offered, so other turns pay nothing. When
a tool error sends the model off course, make the error result
name the tools that work instead, such as the document readers
when the search index has no content.

When a next-step note runs into the answer after a tool failure, inspect
persistence before changing the prompt.

Bob does not want narration banned:
progress notes between tool calls show work is happening, and a
prompt rule against next-step notes did not stop the leak anyway.
Treat a note running into the answer as a persistence fault and fix
it in code; keep any prompt rule to not naming tools. The live
stream closes the text part before each tool call, but the chat
service saves all of a turn's text deltas as one part ahead of the
tool parts, so the run-in shows only after a reload or Regenerate.
Read the raw rows, one per part, before diagnosing: a dump that
joins text parts with no separator fakes the same run-in.

To retest a failure that depends on a tool path, such as a leak
after a tool error, read each run's tool calls in the service log
and judge only runs that took that path; a regeneration may skip
it. To force that path, make the tool fail on every call with a
temporary, marked stub in its handler, such as an error saying it
is not ready and to use other tools, and remove it after the test;
do not change the tool's real error message for a test. Regenerate
replaces the stored answer, so ask Bob to say check after each one.
