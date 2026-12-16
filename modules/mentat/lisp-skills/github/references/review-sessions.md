# Coordinate, recover and refresh review sessions

Sweep unread inbox and review-requested:@me. Search pull/N excluding coordinator. Compare
state, live head and reviews by gh api user login. Missing request may mean merged; offer
cleanup. For moved heads fetch pull/N/head, log OLD..NEW and send existing owner both SHAs
with :title and :status :followup. Recover missing owner via :include-unregistered t and pass
session_file to replacement to recheck findings.

For new requests use worktree:create-review then sessions:create with :parent, :reply t,
github-pr:OWNER/REPO#N subject and pinned handoff. Batch with local helper, mark dispatched
items read. Delegate approved posting to reviewer with live SHA, abort on mismatch. Act once
on first report, acknowledge duplicates. Wait for URL before cleanup. For attention requests
give mechanism and choice only: verdict disagreements, tradeoffs, author questions, unowned
rollout, unverified merged fixes or cleanup.
