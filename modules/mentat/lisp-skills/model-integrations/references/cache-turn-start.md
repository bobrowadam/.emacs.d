# Fix and measure turn-start cache misses

Prefer explicit breakpoints. Otherwise per-turn text either stays verbatim in history or the
next turn misses. Present both:
- Verbatim replay repeats snapshots and directives; Bob treats that as a quality risk, so
lead with it.
- Diffs break text meant to recur.
- A warm-up resending the exact next-turn history with minimal output keeps history clean but
costs more. Build it through the real history path; probe A, W, C expecting a miss on W, hit
on C.
Check other branches adding per-turn text. Report uncached tokens and TTFT cost. Ship
independent fixes separately.

Adapters: translate existing neutral cache marks to the provider field on the accepting
surface. Fix system-prompt caching parity. Keep compaction checkpoints in an unmarked block
after the stable developer prefix; count all marks. Keep the token estimate on the same
builder. Verify live through the adapter: turn 1, turn 2, post-compaction with one nonce.
Name untested placements in the PR.

Production: first call per turn only, by model. Warm means a known previous turn within TTL
and no compaction; log gap and compaction flag at turn start. Report hit ratio and read-token
share with first-content latency; backtest alert thresholds.
