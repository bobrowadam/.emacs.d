# Diagnose prompt-capture failures in Pi bridges

1. Find the provider package and version in the profile's settings and the throw site in
installed source. A prompt-capture error can be a deliberate local refusal; diagnose the
handoff before auth. Listed causes are hypotheses.
2. Read claude-bridge-diag.log and claude-bridge.log in the effective PI_CODING_AGENT_DIR. If
the excerpt is missing, (setenv "CLAUDE_BRIDGE_DEBUG" "1") in Emacs, restart the session's
Pi, retry a harmless prompt and find "prompt-capture: no match" (honor
CLAUDE_BRIDGE_DEBUG_PATH). Use its offset; never paste full logs. Unset and restart afterward.
3. Compare Pi's prompt builder section order with the bridge's src/transcript.ts (or pi-ai's
getCurrentSystemMessage). A built-in missing from SECTION_RANK moves a section without
changing text. Replay system message patches from the JSONL by section, render both orders
and compare lengths and first divergent offset. Print names, lengths and offsets only.
Offline parity isn't a live smoke test.

Read prompt-override-offline, cache-warning-offline, bridge-side-fork or bridge-upgrade for
those tasks.
