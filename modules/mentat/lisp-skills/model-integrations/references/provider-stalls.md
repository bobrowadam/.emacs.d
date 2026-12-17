# Tell provider stalls from thinking time

1. Split slow turns by call from webapp_agent_model_stream_timing by session. Hundreds of
tokens after 30 s of silence isn't decoding; unstalled Claude runs 70+ tokens/s.
2. In a raw HTTP probe without retries, time headers separately from the first event. Stalls
hold headers even at low effort; Bedrock Runtime clusters near 30 s and 60 s.
3. Compare routes (Runtime us., global., Mantle) with ~14 interleaved low-effort calls,
single and bursts of four; count calls over 15 s.
4. Check CloudWatch AWS/Bedrock TimeToFirstToken p95/p99 weekly on the called ModelId; p99 is
a floor on stalls.
5. Read git log -S on the base-URL setting before proposing a route change. Ship
cross-cutting fixes like hedging as their own issue.
