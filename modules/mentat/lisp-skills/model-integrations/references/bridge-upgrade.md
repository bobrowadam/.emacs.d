# Check and upgrade the Claude bridge

1. Read the Pi executable and --extension sources from the Emacs process-command; Mentat may
pass its own pin from bob-mentat.el. Resolve settings symlinks.
2. npm view pi-claude-bridge version peerDependencies engines --json; read the changelog and
the published fix. Don't patch the npm cache.
3. With approval for a provider call, probe in a disposable dir without inherited gateway
credentials:

```sh
PI_CODING_AGENT_DIR="$probe/agent" "$pi" -p --no-session --no-extensions --no-tools \
  -e "npm:pi-claude-bridge@$version" --model "$bridge_model" 'Reply with exactly OK.'
```

4. pi install npm:pi-claude-bridge@VERSION under the right agent dir (pi update doesn't move
pins). Update and evaluate the Emacs declaration live; verify --list-models. Report
registration, isolated turn and live retry separately. Don't restart unrelated sessions.
5. Commits: pins live in ~/.pi and ~/.emacs.d alongside Bob's unrelated edits. Stage only the
pin line (git apply --cached one hunk), check git diff --cached -U0, and recheck status
before follow-ups.
