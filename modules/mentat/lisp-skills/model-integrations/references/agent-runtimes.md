# Agent runtimes for services

Checked against pi-durable 1.10.0 and Effect 4.2.1; recheck versions, both are experimental.

## pi-durable
- Harness.open(storage, { models, registry }), then root().submit(input).wait(). Tools via
defineTool in defineExtension.
- Built-ins are only read, write, edit and bash; read-only agents need their own grep, find
and ls. Needs matching pi-ai and chord, Node >= 22.19.
- Storage: Memory, SQLite, JSONL, IndexedDB or Chord StoreStorage; no Postgres. Custom
backends must pass registerStorageConformance.
- Single writer per store, no cross-process locks: one store per conversation plus routing or
epoch-fenced leases. SQLite on EBS means one pod and Recreate deploys.
- MemoryStorage keeps hooks, telemetry, usage and subagents, but no resume or durable history.
- Resumed runs finish without the original caller, so effects like Slack posts must be driven
from stored state.

## Effect 4
- AI, workflow, cluster and chat live in effect; Effect 3 services must migrate first.
- LanguageModel, Toolkit and Chat.Persisted resolve one step; the host writes the loop and
compaction. Providers: ai-openai, ai-anthropic, ai-amazon-bedrock.
- workflow and cluster give multi-pod durability on Postgres; retries are per activity, not
per model request.
