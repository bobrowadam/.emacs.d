# Compare model latency for agent turns

1. Read the adapter's thinking, effort, streaming and caching kwargs; call its helpers from
the probe.
2. In a private temp dir, use the real system prompt and ~5 prompts: simple, pasted document,
drafting, multi-step, one canned tool turn.
3. Run in the service pod with its venv: kubectl exec -i deploy/SVC -- env
PYTHONDONTWRITEBYTECODE=1 /app/.venv/bin/python - < probe.py (check PID 1's interpreter).
4. Check rollout status, smoke one turn, print one JSON line per turn appended locally, and
skip finished keys on rerun.
5. Warm each cache first. Interleave configurations sequentially; two repetitions per cell.
6. Report medians, per-prompt breakdown and a quality read of saved answers. Price uncached,
cache reads, writes by TTL and output separately at the platform's regional rates.

Measure from request start: first content, first nonempty text_delta, last delta, stream end.
Use usage.output_tokens and thinking_tokens. Tokens per second after first content is
delivery throughput, not decode speed. Sum tool turns across calls. Measure in users'
languages; Hebrew costs more.

Answer every tool_use block; save answer text with timings. See stream-bursts,
provider-stalls and production-time.
