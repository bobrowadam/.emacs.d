# Agent runtimes for services

Facts checked against pi-durable 1.10.0 and Effect 4.2.1. Recheck the
versions before relying on them; both mark these APIs experimental or
unstable.

## pi-durable (`@earendil-works/pi-durable`, MIT)

- Durable harness: `Harness.open(storage, { models, registry })`, then
  `root().submit(input).wait()`. Tools come from `defineTool` with
  pi-schema parameters inside `defineExtension`, installed in a registry.
- Built-in tools are only read, write, edit and bash
  (`/tools`). A read-only agent needs its own grep, find and ls.
- Needs pi-ai and chord at the same version, and Node >= 22.19.
- Storage: Memory, SQLite (node or Cloudflare Durable Object), JSONL,
  IndexedDB, or Chord `StoreStorage`. No Postgres backend; a custom one
  implements the large `Storage` interface and runs
  `registerStorageConformance` from `/testing`.
- One process writes a storage at a time, with no cross-process locking.
  Scale-out means one store per conversation plus routing or a lease with
  epoch fencing in the commit transaction; Cloudflare Durable Objects are
  the reference host. SQLite on EBS forces one pod and `Recreate` deploys.
- With `MemoryStorage` it keeps no state past the process, so it gains
  embedding fit (no agent dir or resource loader), OTel telemetry,
  `beforeTool`/`afterTool` hooks, usage tracking and subagents, but not
  resume, parked tools or durable history.
- A resumed run finishes inside the harness; the caller that waited on it
  is gone, so the effect it should produce (a Slack post) must also be
  driven from stored state.

## Effect AI and durability (Effect 4)

- Effect 4 folds AI, workflow, cluster and chat into the `effect` package;
  the Effect 3 `@effect/ai` line has stalled. A service on Effect 3 must
  migrate first.
- AI: `LanguageModel`, `Tool`/`Toolkit`, `Chat` with `Chat.Persisted`, MCP
  client and server, GenAI telemetry. Tool calls resolve one step; the
  agent loop, repo tools and compaction are the host's to write.
- Providers: `@effect/ai-openai` (has `apiUrl`), `@effect/ai-anthropic`,
  `@effect/ai-amazon-bedrock` (Converse API, accepts a Bedrock API key).
- Durability: `workflow` (Activity, DurableDeferred, DurableClock) and
  `cluster` (sharded entities, SQL message and runner storage on Postgres,
  Kubernetes runner discovery, `Singleton`, `ClusterCron`) give multi-pod
  ownership on the service's own database. Retry granularity is the
  activity, not the model request.
