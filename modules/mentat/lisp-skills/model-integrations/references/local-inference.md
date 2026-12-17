# Set up local inference in Mentat

1. Inventory read-only: sysctl hw.model hw.memsize, system_profiler SPDisplaysDataType, df
-h, memory_pressure -Q, installed runner and whether it serves. Separate download size,
resident memory and context headroom. Verify tag, quantization and backend from primary
sources; compare backends, not runner names (Ollama can use MLX). Check artifacts and
tool-call support before downloading; keep a second runner as fallback.
2. Read Pi docs/models.md, models-configuration.md and the runner's API docs.
OpenAI-compatible runners use models.json with openai-completions and loopback /v1. Use a
separate trial profile; check its allowlist.
3. Load one model. Set server context explicitly and match contextWindow. For privacy bind
loopback, disable runner cloud features and audit extensions and tools separately.
4. Verify the listener (lsof) and GET /v1/models, then stream once with curl --fail-with-body
-sSN --max-time. On oMLX 507 compare load estimate with ceiling. For memory, identify VM
owners and Docker containers before proposing anything; stopping needs approval separate from
pausing. Rank other apps by bundle as rough footprints. Don't raise memory guards to pass.
5. Through Mentat, verify a real read tool result on a disposable marker file, then ambiguous
and no-tools prompts for judgment. Compare candidates on identical tasks; record outcomes,
malformed calls, cold and warm TTFT and wall time.
6. Removal: inventory app, store, cache and profile separately; keep transcripts and Pi
sessions/; verify listener gone and disk reclaimed.
