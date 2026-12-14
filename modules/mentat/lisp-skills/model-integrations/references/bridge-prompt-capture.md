# Diagnose prompt-capture failures in Pi provider bridges

1. Locate the provider package and version in the affected Pi profile's settings, then find the throw site in that installed source. A `prompt-capture` error can be a deliberate local refusal before Claude Code sees the turn. Diagnose the prompt handoff before touching authentication. Treat causes listed in the error as hypotheses, not findings.
2. Check `claude-bridge-diag.log` and `claude-bridge.log` in the session's effective Pi agent directory (`PI_CODING_AGENT_DIR`, not necessarily `~/.pi/agent`). The always-on diagnostic identifies the failed request but may not include the changed text. If the excerpt is missing, in Emacs evaluate `(setenv "CLAUDE_BRIDGE_DEBUG" "1")` with `M-:`, then reload the affected session **so Pi actually restarts** (or start a fresh session in the same profile). Retry with a harmless short prompt on `claude-bridge`. Look for `prompt-capture: no match` in the debug log; honor `CLAUDE_BRIDGE_DEBUG_PATH` if set. Use the logged offset to locate the first changed section. Don't paste full logs: they can contain instructions and tool results. Afterward unset with `(setenv "CLAUDE_BRIDGE_DEBUG")` and restart the debug-enabled session again.
3. Before blaming a prompt-writing extension, compare the installed Pi prompt builder's section order with the bridge's transcript-to-prompt conversion (look for `toBridgeContext` and `SECTION_RANK`). Check newly introduced built-ins such as `model`: a missing rank can move a section past `cwd` without changing any of its text, so an exact capture lookup fails. When needed, replay system message patches from the affected Pi JSONL up to the failed turn, applying entries by section name and deleting nulls. Render in both orders and compare prompt lengths and the first divergent offset against the log. Print only section names, lengths, and offsets. An exact offline reproduction identifies the mismatch; it is not a live smoke test of a corrected bridge.

## Reproduce a missing-history cache warning offline

1. Check the installed bridge's `src/index.ts` for `__test.noticeDroppedTurn` and the warning threshold. The detector compares the previous request's trailing user messages with the same positions in the next request. A `context` hook alone isn't proof: a block reconstructed at its original position can stay stable, while one moved to the newest prompt loses the cached prefix.
2. In an isolated Pi session with a fake `agent.streamFunction`, capture the actual provider `context.messages` for four successive synthetic prompts (three transitions). Keep assistant replies, omit system messages and use one session ID. Exercise each suspected injection separately. Don't substitute saved JSONL for the provider input: missing messages are precisely what it omits.
3. From Mentat's `pi-extensions/`, use Node ESM with `NODE_PATH=$PWD/node_modules`. Resolve Pi's ESM-only peer exports explicitly when loading the installed TypeScript bridge. Point `JITI` at the installed `node_modules/.pnpm/jiti@*/node_modules/jiti/lib/jiti.mjs` and `BRIDGE` at the affected package's absolute `src/index.ts`.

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
   console.log({ warnings });
   ```

4. For per-prompt content, return a hidden `message` (`display: false`) from `before_agent_start` so Pi saves it once. If the content needs the new request's entry ID, finalize the following custom message in `message_end`: the request is then saved but the custom message isn't yet. Stop reinserting saved blocks from `context`. Exclude them from any scorer that already receives their content separately.
5. Repeat with a fresh detector process. Verify zero warnings **and** that the old prefix survives, each eligible prompt has one saved block, and replay and compaction don't surface or duplicate it. Report detector evidence separately from live cache usage; no Claude request is needed for this check.

## Trace a Claude Bridge side fork offline

1. Pair foreground and side requests as in `prompt-cache-and-token-counting.md`. Compare their Claude JSONL `attachment.type == "prompt_snapshot"` records closest to the requests. Prefer snapshots containing both `systemPrompt` and `tools`. Compare the arrays separately; report only lengths, first differing section and offset. A new process can rediscover changed project instructions, role text or skills while the parent still uses its frozen versions. Identical tools and history don't rule out a prompt rebuild.
2. Reproduce with the installed Pi CLI and bridge in a private temporary cwd. Start from a clean environment with PATH, disposable HOME, PI_CODING_AGENT_DIR and CLAUDE_CONFIG_DIR, `PI_OFFLINE=1`, `CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC=1`, `CLAUDE_BRIDGE_TRACE_DIR` under the sandbox, a dummy `ANTHROPIC_API_KEY` and `ANTHROPIC_BASE_URL=http://127.0.0.1:PORT`. Serve a loopback Messages SSE stub returning a fresh message ID and a short text reply per call. Use only synthetic inputs. Keep the two processes in the same sandbox but give each its own `--session-dir`.
3. Run `pi --mode rpc --no-extensions -e /absolute/path/to/pi-claude-bridge/src/index.ts --model claude-bridge/MODEL --session-id UUID --session-dir PARENT`. Complete two prompts, keep the parent open, then start the same command with `--session-dir SIDE --fork PARENT_JSONL`. Send one side prompt. Repeat in fresh sandboxes varying one factor: edit a loaded AGENTS.md before the fork, change only the side ID, or start the side with the parent ID and send RPC `{"type":"clone"}` **in the side process** before its first prompt. Check success and `cancelled: false`. Clone replaces the invoking session; never run this control in the foreground session.
4. Read `decision` events from `run-*/events.jsonl`. Compare `path`, `reason`, `commonPrefix`, `priors`, Pi IDs and Claude session IDs. `rebuild / prompt-changed` can coincide with a full history match. A fresh ID alone can produce `rebuild / no-state`; RPC clone can deliver a fork event with parent provenance and yield `fork / dirty-tail` under a distinct ID. Verify on the installed version. Compare wire systems, tools and prior messages, distinguishing a moved `cache_control` marker from changed text. This proves routing and prefix preservation, not a billed cache hit; verify savings separately with real usage.

## Check and upgrade the bridge

1. Read the effective Pi executable and just the package source arguments from the affected Emacs process's `process-command`. Check `--extension` even if the settings pin looks right: Mentat can launch with `--no-extensions` and pass its own pinned source from `bob-mentat.el`. Resolve profile settings symlinks so shared settings are changed only once.
2. Run `npm view pi-claude-bridge version peerDependencies engines --json` to identify a compatible candidate. Read the upstream changelog across the intervening releases and inspect the published code at the failing boundary. Prefer a verified release fix over patching the installed npm cache; a package reinstall overwrites a local patch. Check for tool or config changes before carrying old settings forward.
3. Before changing either pin, use the same Pi executable in a disposable working directory with a fresh agent directory. With approval for a provider call, reuse the intended Claude Code login and send one harmless prompt with no tools or session file. Remove inherited Anthropic gateway and API credential variables from the probe's environment if testing the subscription login rather than a gateway.

   ```sh
   PI_CODING_AGENT_DIR="$probe/agent" "$pi" -p --no-session --no-extensions --no-tools \
     -e "npm:pi-claude-bridge@$version" --model "$bridge_model" 'Reply with exactly OK.'
   ```

4. Install the exact version with `pi install npm:pi-claude-bridge@VERSION` under the applicable `PI_CODING_AGENT_DIR`; `pi update --extensions` doesn't move a version pin. Update the explicit Emacs declaration if one is in use, then evaluate just that declaration in live Emacs so future launches pick it up. Verify model registration with `--list-models` using the intended profile and explicit extension source. Report that registration and the isolated turn separately from a live Mentat retry. Running sessions keep the old code until restarted; don't restart unrelated sessions as part of the update.
5. When asked to commit, the pins live in separate repos (`~/.pi` for `agent/settings.json`, `~/.emacs.d` for `bob-mentat.el`), and both files often carry Bob's unrelated uncommitted edits. Stage only the pin line in each: build the staged blob from `HEAD` with just the version replaced and `git update-index` it, or use `git apply --cached` with a one-hunk patch. Check `git diff --cached -U0` before committing, then list the edits left unstaged. Re-run `git status` and `git log -1` before any follow-up commit request, since Bob may have committed the rest in the meantime.
