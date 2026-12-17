# Compare compaction thresholds offline

1. Find the prior comparison in todo.org and sessions; note which thresholds it tested.
Compare like workloads by model and profile.
2. Use deduplicated usage (see subscription-burn) in branch order. Separate warm, idle,
manual and unknown resets; leave ambiguous causes unclassified. Don't rescale counts across
tokenizers or treat keepRecentTokens as kept history under Ledger.
3. Replay observed growth at current settings first; model resets from measured next-prompt
size and surviving prefix. Report discrepancies with actuals.
4. Sweep both sides of the threshold with idle policy fixed; compare total cost including
output and extra resets. Recommend a reversible trial, not an optimum.
