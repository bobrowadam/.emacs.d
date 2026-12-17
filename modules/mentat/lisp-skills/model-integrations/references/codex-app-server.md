# Codex subscription integration

Read the official Codex auth and App Server docs first.

- Check CODEX_HOME in the actual launcher environment. login status doesn't prove a turn
works. Probe with env -u CODEX_HOME codex app-server --listen stdio:// or set CODEX_HOME only
on that child.
- Send initialize with your clientInfo, then initialized. Compare account/read with the
intended account, reporting only match or mismatch. Never read or transfer the credential
file.
- thread/start with ephemeral, read-only sandbox, approvalPolicy never and a disposable cwd;
turn/start asking for an exact marker without tools. Require turn/completed and the text.
Handle JSON-RPC errors and kill the child.
- Chat-only adapters pass environments: [] where supported; read-only still allows reads.
Verify fields with generate-json-schema --experimental. Never forward host tools or grant
approvals.
- Repeat at the host boundary. In Emacs probe in batch first. Say whether the adapter is
active live only or also at next launch.
