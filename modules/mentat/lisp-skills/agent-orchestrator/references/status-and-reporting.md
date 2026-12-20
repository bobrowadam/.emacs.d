# Refresh task status and render the exact report format

Status is read-only. Batch role-required unread inbox (`inbox:items`),
`sessions:list-children` walked recursively (parent ID only; rows lack
reply text) and `agent-orchestrator:latest-reply` for every registered descendant including
idle and closed; never call a child unchanged unread. For blocked or followup
children, reread with a large :max-chars and pull the questions or
decisions heading: truncation drops the middle, where they sit.
Reply timestamps are UTC; convert before ordering against Bob's
messages. A topic or recheck narrows scope. Verify actual task state; elapsed time and closed buffers aren't blockers. Sweep worktrees and read references/reconciliation.md for PRs, tracker, reminders
and earlier answers. Poll only on request: send each child a short request without
resuming. Flag unfinished unregistered work as gone; offer a replacement.

One task: concise prose. Multiple: first line exactly `Status report`, then one line per task starting `- Decision: `, `- Blocked: `, `- Active: ` or `- Done: ` in that
order. No headings or closing prose. Link task and session; give result, uncertainty,
next action and decision priority. Distinguish verified from
reported.

If role requires cards instead, read (doc 'questions). One authorization per item with
purpose and reason, links defined this reply. End choices with skip.
Skips and unanswered items return updated next status; never forward them.
