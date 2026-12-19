# Verify products, papers and benchmark comparisons

Map via ASK or SEARCH, verify behavior against vendor docs and engineering sources via
:domains and PAGE-FIND. Label verified facts, vendor claims and inference. Compare same user
action, exact trigger and input; identify heuristics and extensions. Lead with closest match
and example. Verify merge and subsequent removals. Attribute unofficial copies as possibly
stale before quoting.

For how an agent tool behaves, read the text its model sees (tool schemas, prompt builders
in source), not user docs: docs often state rules the model never receives. Before
concluding, search the upstream tracker for the failure (gh search issues --repo R
"term1 term2" --include-prs); try several two-word queries, since long ones return
nothing, and report open issues and unmerged PRs as unfixed.

Check methods and results for denominator, sampling, comparisons and limits. Fetch linked PDF
if HTML incomplete. Define decision and metric before selecting benchmarks. Compare live
agent runs on matched tasks, model and effort. Separate verified outcomes, total cost
including failures and time to verified result. Replay tests client, not choices. Cheap
pilots validate setup only.

When sources propose changing an existing design, check whether their baseline matches
ours before treating results as evidence against it. Before recommending the change, ask
whether our own logs show the failure: count it mechanically (e.g. Pi transcripts under
~/.pi/agent/sessions, parsed with jzon) rather than with a model judge, compare against a
baseline rate, and inspect what the recovery step actually fetched. Recommend no change when
the data shows the current design working; Bob prefers evidence over plausible upgrades.
