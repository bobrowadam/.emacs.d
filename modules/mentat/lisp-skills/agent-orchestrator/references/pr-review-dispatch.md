# Dispatch pinned PR reviews and refresh status

Read PR metadata, size, body, base and head. Per PR combine
worktree:create-review and sessions:create in one form: returned directory, :parent own ID,
:subjects github-pr:OWNER/REPO#N, model claude-bridge/claude-opus-5-5, :handoff (not
:prompt). Capture session_id. Mark dispatched requests read. Give Bob link, short SHA,
summary and risks.

Handoff: PR, author, scope, size, detached SHA from checkout, stacked diff against actual
base, risks grounded in body. For prompt cuts supply eval evidence; flag only concrete
non-inferable losses. Follow repo review skill, split separable large reviews with
review-workers, validate via kernel jobs. Confirm live head, report full SHA and new-side
permalinks. Full final reply; message only verdict, counts by severity and decisions. No
posting, edits, commits, push, merge, deploy, tracker writes or cleanup.

Refresh state, head and Bob's reviews together; search review-requested:@me. Reuse owner for
moved open heads with both SHAs; dispatch new requests when authorized. After approval ask
owner to recheck head and post. For merged or reviewed current heads follow cleanup policy;
read FINISH result or queued job, don't repeat.
