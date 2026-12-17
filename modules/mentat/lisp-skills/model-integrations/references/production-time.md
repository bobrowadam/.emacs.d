# Find where agent turns spend time in production

Turns, over about a week:
1. From webapp_agent_model_stream_timing sum first_content_ms, generation and
inter_call_gap_ms by iteration.
2. From webapp_agent_turn_usage compare p50 and p90 first text and end by iteration count.
3. From webapp_agent_tools count single-tool rounds by MV_FIRST(tool_names); keep to ~3 days,
allow 150 s.
4. Rank loop changes first (batching, prefetching, concurrent read-only tools), then effort,
perceived latency, input size and stall hedging. Probe vendor levers on the proxy first. Give
each its saving, risk and smallest experiment; recommend one.

Sub-agent tools: sample Langfuse traces (OTel trace ID). Report setup, model calls per tool
call, model vs non-model time and final call tokens. Regress final duration on tokens to
infer hosted-search time; say it's inferred. Count parallel calls per turn and bound with one
direct low-effort search.
