# Review Actions workflows that run agents or bots

Assume any text the agent reads can steer it; probe around controls.

- Agent pushes run PR CI with secrets and `id-token: write` before later
  gates. Grep `secrets.` and `id-token`; reuse CI's Dependabot handling (dummy
  keys) and scope `id-token` to jobs that need it.
- Preview deploys run PR scripts, manifests and pods with cloud credentials;
  gates that run after the preview don't protect it.
- Read the live ruleset (`gh api repos/O/R/rules/branches/main`) for
  `dismiss_stale_reviews_on_push` and `require_last_push_approval`.
  `gh pr review --approve` doesn't pin a commit; REST `commit_id` does.
- A fixed heredoc delimiter in `$GITHUB_OUTPUT` breaks on newline values, and
  Git paths can hold one; the later duplicate key wins. Probe in a scratch repo.
- Allowlisted upload hosts (github.com, npm, PyPI) can carry data out.
- A Node helper holding a key under the agent's user opens its inspector on
  `kill -USR1`. Require `--disable-sigusr1`.
- Anchored path gates such as `^\.claude/` miss nested agent config.
- `persist-credentials: false` makes a later `git fetch` fail on private or
  internal repos.
- Lisp strings don't treat `\n` as an escape. In `run-command` shell text,
  write `printf '\\n'`.
