# Check compatibility, defaults and provider telemetry

Trace all endpoint callers including evals. Bradwell services roll in parallel before
clients; tabs and add-ins keep old bundles. Stage required fields with defaults first. Check
clock skew and polling paths for client-side moves. Verify API assumptions read-only when
authorized. Separate formatting from semantic commits, compare locked defaults,
missing/empty/malformed settings and implicit middleware. Confirm pinned dependency version
and round-trip explicit false.

Compare model counting, streaming and actual dispatched settings after overrides. Stub
pre-output retries and verify effort per fallback. Mock pinned SDK HTTP 429 vs 200 SSE error,
advance fake monotonic clock for backoff. Compare time to content and logged retry vs switch.
Match stream and nonstream events against alert filters, direct SDK paths and window vs
cadence.

When a PR moves production data to another model provider or account, flag its data terms
(account type, training opt-out, retention) as a finding. When it removes the old path,
confirm the new CLI or binary is in the production image and its secret
exists before deploy, since merge deploys with no fallback. Flag lost per-tool logging.

When a PR hides or redirects a feature's UI while its backend and stored data stay, grep
that backend for schedulers or notifications, then count its active prod rows (aggregate
only: rows, owners, internal vs external domain) via postgres. Users with live data lose
access while jobs keep running; flag it with counts and leave the handling to Bob.
