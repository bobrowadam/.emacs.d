# Review Actions workflows that run agents or bots

Assume the agent can be steered by any text it reads. Look for ways around the
controls rather than trusting the prompts.

- Agent pushes run in `pull_request` CI with its secrets and `id-token: write`,
  before any later gate; checking only branch shape doesn't gate content. Grep
  CI for `secrets.` and `id-token`, and check each job's real need: copy how
  CI already handles untrusted heads such as Dependabot (dummy keys), and scope
  `id-token` to the jobs that use it.
- Preview deploys run PR scripts, manifests and pods with cloud credentials and
  env secrets. A gate that runs after the preview doesn't protect it.
- Read the live ruleset (`gh api repos/O/R/rules/branches/main`) for
  `dismiss_stale_reviews_on_push` and `require_last_push_approval`.
  `gh pr review --approve` doesn't pin a commit; the REST API's `commit_id` does.
- A fixed heredoc delimiter in `$GITHUB_OUTPUT` breaks on values that contain a
  newline, and Git paths can contain one. Probe it in a scratch repo. The later
  value of a duplicate key wins.
- Allowlisted hosts that accept uploads (github.com, npm, PyPI) can still carry
  data out.
- A Node helper holding a key under the agent's user opens its inspector on
  `kill -USR1`. Require `--disable-sigusr1`.
- Anchored path gates such as `^\.claude/` miss nested agent config.
- `persist-credentials: false` makes a later `git fetch` fail on private or
  internal repos.
- Lisp strings don't treat `\n` as an escape. In `run-command` shell text,
  write `printf '\\n'`.
