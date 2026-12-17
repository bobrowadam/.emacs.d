# Compare real Pi RPC with forced history reload

Fully isolate state with installed Pi. Verify profile directory, registry, JSONL and
checkout. Set matching NODE_PATH in daemon only if needed. Use fixture openai-completions
provider with dummy key, loopback /v1 and explicit --model. Check unique prompt and stream
delta, stop and [DONE]. Proves transport not live model or composer.

Create view via mentat--buffer-create, attach :role :none, submit in :ready-handler. Wait
settlement. Check daemon errors even if final text correct. Save text, properties and
line-prefix display. Call mentat--buffer-invalidate-history-identity then
mentat--buffer-reload-history; await success callback before comparing, report errors
separately. Stop listener and daemon on all exits.
