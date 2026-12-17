# Prompt-cache reuse and input-token counting

Use when a cache hit rate or token estimate looks wrong.

Cache-break alert: print cacheRead, cacheWrite and input per request in order. It's real only
if the flagged read falls short of the previous full prompt. If equal, the write is new
content, usually a large tool result; mentat-cache-health.el doesn't check the read.

Probes against service settings: pass the key under a name settings don't read and dummy
other required variables. For research-py export (bradwell-dev::pytest-environment
WORKFLOW-TEXT) to the child.

Read cache-prefix-probes, cache-turn-start, bedrock-throughput, subscription-burn,
compaction-thresholds, injected-context or model-switch-tokens for those tasks.
