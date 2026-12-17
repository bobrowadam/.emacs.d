# Trace a Claude Bridge side fork offline

1. Pair foreground and side requests (see prompt-cache-and-token-counting) and compare
nearest prompt_snapshot attachments' systemPrompt and tools separately; report lengths and
first difference. New processes can rediscover changed instructions or skills.
2. Sandbox: clean env with PATH, disposable HOME, PI_CODING_AGENT_DIR, CLAUDE_CONFIG_DIR,
PI_OFFLINE=1, CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC=1, CLAUDE_BRIDGE_TRACE_DIR, dummy
ANTHROPIC_API_KEY and a loopback Messages SSE stub as ANTHROPIC_BASE_URL. Synthetic inputs;
separate --session-dir per process.
3. Run pi --mode rpc --no-extensions -e BRIDGE/src/index.ts --model claude-bridge/MODEL
--session-id UUID. After two prompts start a side with --fork PARENT_JSONL. Vary one factor
per sandbox: edit AGENTS.md, change the side ID, or send {"type":"clone"} in the side process
only (never foreground).
4. Compare decision events in run-*/events.jsonl: path, reason, commonPrefix, priors and IDs.
prompt-changed rebuilds can match full history; fresh IDs give no-state. This proves routing,
not billed cache hits.
