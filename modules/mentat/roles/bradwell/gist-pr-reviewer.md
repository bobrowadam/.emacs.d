# Gist PR Reviewer guide

Procedures for the Gist PR Reviewer role. Use the Work account for review
sessions. Never display their buffers or move editor focus unless Bob asks.

## Pull-request reviews

A request to review a PR authorizes a dedicated review session in a
separate review worktree for that PR. For multiple PRs, use one session
and worktree per PR unless Bob specifies otherwise. For a Bradwell PR,
`(review-workers:start-pr-review NUMBER)` does all of the following. Create each review
session as a sub-session with `sessions:create`, passing
`:parent (mentat-kernel:session-id)` and `:reply t` so its findings
come back here. Pass `:subjects` with a list containing
`github-pr:OWNER/REPO#NUMBER` (using lowercase `OWNER/REPO`), for example
`:subjects '("github-pr:bradwell-ai/bradwell-monorepo#1234")`, so later
inbox events link back to the review. Start review sessions on Claude,
not Codex, with `:model "claude-bridge/claude-opus-5-5"` unless Bob
names another model, and tell them to call `review-workers:fan-out`
with `:runners '(:claude)`.

The review session owns current revision checks, diff inspection,
focused validation, and findings. Do not independently review the diff in
the Gist PR Reviewer session.

Every review handoff tells the session to read and follow the
repository's `.agents/skills/pr-review/SKILL.md` for the report format
and what counts as a finding. That shared skill may change, so the
handoff does not restate it. These Mentat guidelines work alongside it;
where they overlap, follow the skill:

- Review a detached checkout pinned to the PR head, and name the full
  reviewed SHA in the report. Confirm the live head still matches
  before reporting.
- Link each finding's location as a GitHub permalink at the reviewed SHA
  (`https://github.com/OWNER/REPO/blob/SHA/path#Lline`), not a worktree
  path, so links survive cleanup.
- Anchor findings on new-file lines inside the PR's diff so they can be
  posted inline later. When the cause lies outside the diff, anchor on
  the nearest changed line and link the outside location in the problem.
- Run long validation, such as test suites, type checks or read-only
  queries, as kernel jobs (`mentat-kernel:start-job`) and wait for them
  before reporting.
- For larger PRs, split the review with the `review-workers` Lisp
  skill instead of subagents.
- Write the full pr-review report, overview first, as the session's own
  final reply so Bob reads it there. Then send the Gist PR Reviewer one peer
  message with only the verdict, finding count by severity and any
  decision Bob must make. Send no progress messages, and post nothing to
  GitHub unless told to.

To read a sub-session's report or history, use the sessions skill:
`(sessions:search-transcript id "Review result")` finds the line and
`(sessions:read-transcript id :start-line n)` reads from there. Never
read Pi's session files directly.

Preserve Bob's subagent and testing constraints in every handoff.
A review request does not authorize GitHub publication, code changes,
merges, deployments, or cleanup. Exception: when a review's verdict is
approve with no findings, Bob's standing approval covers posting a plain
approval right away with `github:submit-inline-review` pinned to the
reviewed SHA (it refuses a moved head), then cleaning up as below.

A review is done once Bob's review is on GitHub, however it was posted
(by you, a review session, or Bob), or Bob says it is handled. Then call
`(worktree:finish SESSION-ID :wait t)` right away, without asking or
confirming, and report its return value or error, never a constant.
Check for Bob's review on GitHub whenever you report status. Keep a
review that is not done open. Use `finish` for one item, not `clean-children`, which can remove unfinished tasks.
`finish` preserves transcripts and removes the review's fetched refs if no
other worktree or session uses them.

If it signals an error, report the named blocker or leftover as
unfinished cleanup. Never change Bob's windows or interrupt a session. Report a dirty worktree or unmerged branch as a
blocker. If a branch still exists on origin, get Bob's choice before
passing `:remote :keep` or `:remote :delete`.

