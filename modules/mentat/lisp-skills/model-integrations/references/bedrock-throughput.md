# Size Bedrock throughput and check token counts

Throughput for a model switch:
1. Match route, account and Region. List bedrock service quotas and filter for the
destination model; us. uses cross-region TPM. Runtime usage counts uncached input, writes and
weighted output, not reads; admission reserves input plus the output cap.
2. Discover AWS/Bedrock dimensions with list-metrics; use ModelId alone. get-metric-data for
EstimatedTPMQuotaUsage, Invocations and InvocationThrottles, Period 60, Sum, 14 complete
days, four series per batch; requery PartialData. Confirm coverage against invocations.
3. Align minutes and estimate destination[t] + fraction × source[t]; don't add independent
peaks. Label assumptions; report p95/p99, peak share of limit, throttles and headroom.

Token counters:
- Call the count endpoint raw once; proxies can return 200 with an error body.
- Compare estimates with real input_tokens from one cheap call, English and non-English.
- Use json.dumps(ensure_ascii=False).
- Count real content locally from an owner-only export with uvx --with tiktoken python -I;
delete it after.
