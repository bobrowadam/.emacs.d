# Observations from earlier experiments

Treat these results as evidence for the tested prompts and settings,
not universal model behavior. Recheck them against the current baseline.

A bare be-concise
reminder cuts filler such as tables, recaps and offers, but not
extra related points on a short question; say the length for a
single-issue question in the reminder if that is the target.
An answer-only-what-was-asked reminder also drops the one unasked
point a careful lawyer would add, and a clause allowing points
whose omission would cause real harm does not bring it back: the
model picks extras by how closely they relate to the question,
not by stakes, so report that trade-off rather than tuning it.

A direct length rule shortened replies where general advice
about working in small steerable steps did not: the model reads
advice to give the most important part first as ordering, not length, and a
stripped prompt with no length or formatting rule still gives
full reviews with headings, even to a yes/no question. When
proposing a length rule, Bob wants it worded first without an
exact word count, such as one short paragraph for a single-issue
question, and the formatting rule kept; offer a number only if
that fails. Bob wants formatting worded as guidance, not hard
rules: no examples inside the prompt, and say when to use a format
("use headings when...") rather than "don't". A soft formatting
hint cannot override a format rule the per-turn reminder repeats,
such as one short paragraph, which packs parallel items into one
dense block; change the reminder and the prompt sentence together.
That concrete size is also the only working length cap: dropping it
lengthens answers by 30–50%, and a vague "keep single-issue answers
short" does not bring them back. A concrete size that leaves the
format open, "a few sentences, formatted to fit the content", keeps
most of the cap and still splits parallel items. Bob wants the reminder a short
pointer back to the prompt's guidance, not a restatement of it.
The reminder sits on the newest message and wins over the prompt, so
give it the prompt rule's exceptions: "no follow-up offers", not "no
follow-ups", when the prompt still asks a clarifying question before
guessing.
After a variant shortens replies, check it on review
and drafting requests too, so it does not cut deliverables.
Check stored `research` calls before attributing shorter answers to
prompt wording. Removing sourcing rules did not consistently stop
research. If only one variant retrieved sources, report that difference
separately: citing results can lengthen an otherwise equally focused reply.
When adapting another product's prompt, such as SolveIt's, map
each rule to the mode it comes from before testing: mixing a
teaching mode's give-a-step-and-stop rule into a concise mode's
thorough-for-open-ended rule leaves the model to ignore one.
SolveIt's modes are system-prompt paragraphs only; per turn it
injects just warnings, such as missing variables, not style
reminders.
Keep the concise mode's closing rule, no follow-up question or
offer after a factual answer, since dropping it brings back
'I can draft…' endings. Before attributing a length or latency
difference to the prompt, read the effective model settings, such
as the reasoning effort default in the service's settings rather
than a literal in the adapter, and compare the reference
product's model: a larger model at higher effort writes longer.

Response modes and research depth: Bob wants Standard kept as
today's behavior and only Fast restricted. A one-round research
sub-agent with every tool failed real legal questions: the model
spent its only round on a legal database, and the forced answer had
no web search left. Fast's single web-search-only round matched
Deep's answers about a third faster on replayed slow production
questions. Messaging channels (WhatsApp, Teams) run Fast, since real
work happens in the web app and Word add-in. Before gating a mode
setting by request source, grep the client for which surfaces send
the field: shared composer components put the picker in add-ins too.
