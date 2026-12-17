# Explain token jumps after a Pi model switch

1. Print provider and usage per assistant request from the session JSONL; compare the last
old and first new request. Small output means a recount. Forks cause writes, not larger
counts.
2. Measure with pi -p --no-session --mode json --no-extensions -e BRIDGE/src/index.ts
--no-tools --system-prompt '' --append-system-prompt FILE from /tmp with a temp agent dir
(settings.json {}, auth.json symlink); add claude-bridge.json systemPromptPreset false for a
second setup. Write the runner as a script file.
3. Tiny prompt gives overhead; sample minus tiny gives the tokenizer ratio. Measured: Claude
costs ~1.66x tokens vs gpt-6.3-astra, plus ~2.1k preset and bridge overhead.

Thresholds: Pi compacts at window minus reserveTokens; Ledger at
min(MENTAT_LEDGER_COMPACT_TOKENS, default 150k, 50% of window). Check getCompactionSettings
before and after edits and live (getenv). Prefer a per-model Pi reserve. Open sessions keep
their spawn environment.
