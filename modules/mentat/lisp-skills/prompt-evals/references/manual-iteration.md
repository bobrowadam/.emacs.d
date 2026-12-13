Bob builds a prompt up from a stripped base in very small
iterations, keeping each added word minimal. Per iteration, pick
one behavior the base never exercised, such as document
citations or product questions, give him one test message and
the expected pass or failure, and propose the smallest wording
only once a test fails. Start with the bare rule, such as the tag
format alone, and compare its word count with the default prompt's
section; add a clause, such as where the tag goes, only after a
test shows that failure. Confirm a pass from the stored reply
text, such as a literal <cite tag, not from the answer reading
well. Never upload customer documents; use the saved test library
or files the agent created in earlier test chats. Write test messages in the language
Bob tests in, such as Hebrew, and name each file to attach. For a
multi-file test, tell him to attach the files as composer chips:
without attachments the agent lists the library, whose listing
reads the search index, so unindexed agent-created files look
absent. For an editing test, ask for a
change the document cannot already contain, such as a new clause,
since earlier test chats may have made the obvious edit.

For memory requests, repeat the exact message in a fresh chat first.
If the agent reports an existing memory, change only the synthetic deal
name and retry in another fresh chat: account memory survives a new chat.
For a new fact, check for a brief acknowledgment of saving in progress,
no claim of completed storage and no same-turn `check_memories` call.
Test the actual save separately after background processing. If the reply
explains internal limitations instead, try the background-saving rule in
`check_memories`' description before expanding the system prompt: the
model sees the description even when it should not call the tool.

Prioritize behaviors whose break is silent or
user-visible, such as citation tags the client renders as chips.
A convention only the client knows, such as a fenced block tag it
renders as a copy card, fails for certain once dropped: restore it
without testing, and test only dropped rules the model might
follow from tool descriptions alone. Before proposing a rule that
puts a rendered tag somewhere new, such as a citation inside a table
cell, check that the client's Markdown renderer handles it there.

Before proposing a rule, grep the tool
definitions for it: tool descriptions still reach the model, so a
rule they already state, such as when to create a document, needs
no prompt words, but still check the output format: a tool can be
called correctly while its result comes back in its provider's
style, such as research links wrapped in parentheses and titled by
domain rather than source name. Check each link's title, wrapping
and position, and that its URL came from the tool.

Read each turn's stored parts in order, not only its text: a failed
tool call can leak the model's next-step note, such as which tool to
try, into the visible reply.

When a tool's gate cannot trigger on
the test account, such as a large-scope offer with only a few files,
the model's stored reasoning stating the gate counts as the pass.

Treat a removed behavior as broken only when unintended, and note
each deliberate break, such as dropped closing offers.
Propose a rule only for a failure seen in a test, not a risk:
an uncited claim is not a failure until shown wrong. Bob accepts
mild excess, such as a short restatement of a proposed edit or
one unasked sentence, rather than adding words for it. Check a
doubtful legal claim against the primary source, such as the
statute text, before calling it a failure, since recollection of
the law can predate an amendment. Bob wants
rules clear and simple, so prefer one standalone sentence over
an exception carved into an existing rule, and weigh a product
change, such as a button, against prompt words. Before adding
context, such as the current date, check what the per-turn
context already supplies.
