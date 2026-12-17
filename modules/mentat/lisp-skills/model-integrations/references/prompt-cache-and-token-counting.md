# Prompt-cache reuse and input-token counting

Use when a cache hit rate or token estimate looks wrong.

Cache-break alert: print cacheRead, cacheWrite and input per request in order. It's real only
if the flagged read falls short of the previous full prompt. If equal, the write is new
content, usually a large tool result; mentat-cache-health.el doesn't check the read.
For a full rewrite, compare each assistant's .message.timestamp (request start) with the
entry .timestamp (finish) in the session JSONL; a long gap means the request stalled past the
one-hour TTL. Check `pmset -g log` for idle sleep, converting to local time (it isn't UTC).
Also check for a compaction entry before the run: past the ledger's idle-compaction threshold,
a missing one is a separate bug, since compacting first shrinks the rewrite.

Probes against service settings: pass the key under a name settings don't read and dummy
other required variables. For research-py export (bradwell-dev::pytest-environment
WORKFLOW-TEXT) to the child.

Read cache-prefix-probes, cache-turn-start, bedrock-throughput, subscription-burn,
compaction-thresholds, injected-context or model-switch-tokens for those tasks.
