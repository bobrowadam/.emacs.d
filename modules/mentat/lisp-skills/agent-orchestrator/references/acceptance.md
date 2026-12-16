# Verify a regression on Bob's actual case

Confirm baseline fails expected assertion, not setup. Run make test
MENTAT_TESTS=/absolute/path/to/test.el from baseline. Check exit status, All shards: and
named FAILED assertion, not last shard. Match actual inputs (linked worktree vs independent
clone matters). Verify affected real entry read-only after activation, including saved
transcript actions. Tell Bob exact control and whether rerun needed.

Before adding robustness, compare observed failures with protected risk and Bob's reference
design. If guard alone causes failures consider removal. Check which clients send a setting
before restricting by surface. For timing comparisons see latency.md.
