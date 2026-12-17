# Compare model latency for agent turns

1. Read the adapter's thinking, effort, streaming and caching kwargs; reuse its helpers.
2. In a private temp dir, use the real system prompt and ~5 prompts: simple, pasted document,
drafting, multi-step, one canned tool turn.
3. Run in the service pod: kubectl exec -i deploy/SVC -- /app/.venv/bin/python - < probe.py.
For an undeployed model, add its alias and price in the worktree and run from
services/research-py with ../../.venv/bin/python -I; give unused required settings dummy
values.
4. Smoke one turn; append one JSON line per turn locally; skip finished keys on rerun.
5. Warm caches. Interleave configurations; two repetitions per cell.
6. Report medians, per-prompt results and a quality read of saved answers. Price uncached,
cache reads, writes and output at regional rates.

Time from request start: first content, first text_delta, stream end. Use usage
output_tokens and thinking_tokens. Sum tool turns. Test in users' languages; Hebrew costs
more. Answer every tool_use block. See stream-bursts, provider-stalls and production-time.
