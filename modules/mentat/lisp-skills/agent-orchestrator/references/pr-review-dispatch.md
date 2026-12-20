# Dispatch pinned PR reviews and refresh status

Local: check origin/main for overlapping edits and new helpers. Give the reviewer the
absolute implementation path; their clean base lacks edits. Pin HEAD and hash
`git diff --binary HEAD` plus untracked names and contents. Recheck for drift after.

PR: combine worktree:create-review and sessions:create (returned directory, :parent own
ID, :subjects github-pr:OWNER/REPO#N, claude-bridge/claude-opus-5-5, :handoff). Save
session_id; mark dispatched requests read. Give Bob link, SHA, summary and risks.

Handoff: PR, author, scope, size, detached SHA, actual stack base, body risks. For prompt
cuts give evals; flag only concrete non-inferable losses. Use repo review skill,
review-workers for large splits, kernel jobs for checks. Read-only. Verify live head;
full review with SHA and new-side permalinks. Message only verdict, severity counts and
decisions.

Refresh state, head, Bob's reviews and review-requested:@me. On head moves reuse owner
with both SHAs. After Bob authorizes posting, owner rechecks head then posts. For merged
or reviewed heads follow cleanup policy; read FINISH result or job, don't repeat.
