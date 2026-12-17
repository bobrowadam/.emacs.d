# Reproduce a missing-history cache warning offline

1. Read __test.noticeDroppedTurn and its threshold in the bridge's src/index.ts. It compares
trailing user messages across requests; a block moved to the newest prompt loses the prefix.
2. In isolated Pi with a fake streamFunction, capture provider context.messages for four
prompts in one session. Test each injection separately. Saved JSONL can't substitute.
3. From pi-extensions/, run Node ESM with NODE_PATH=$PWD/node_modules, JITI at the installed
jiti.mjs and BRIDGE at src/index.ts:

```js
const { createJiti } = await import(process.env.JITI);
const peers = ['pi-ai/compat', 'pi-ai', 'pi-coding-agent'].map(n => '@earendil-works/' + n);
const loader = createJiti(import.meta.url, {
  alias: Object.fromEntries(peers.map(p => [p, new URL(import.meta.resolve(p)).pathname])),
});
const { __test: bridge } = await loader.import(process.env.BRIDGE);
let warnings = 0;
bridge.setPiUI({ notify: () => warnings++ });
for (const messages of requests) bridge.noticeDroppedTurn('probe', messages);
```

4. Save per-prompt content once as a hidden before_agent_start message (finalize ID-dependent
content in message_end); stop reinserting from context.
5. Verify zero warnings, preserved prefix, one block per prompt and clean replay and
compaction.
