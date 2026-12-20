# Refresh task status and render the exact report format

Status is read-only. Batch unread inbox (`inbox:items`),
`sessions:list-children` walked recursively (rows lack reply text) and
`latest-reply` for every descendant, idle and closed too; never call a
child unchanged unread. For blocked or followup children, reread with a
large :max-chars: truncation drops the middle, where questions sit.
Reply timestamps are UTC; convert before comparing with Bob's messages.
A topic narrows scope. Elapsed time and closed buffers aren't blockers.
A child that orchestrates its own sub-sessions owns them: report its
subtree as one item and send Bob's answers for them to it, not to the
grandchildren, since direct routing bypasses its coordination.
Sweep worktrees; read references/reconciliation.md. Poll only on
request. Flag unfinished unregistered work as gone; offer a replacement.

One task: concise prose. Multiple: first line exactly `Status report`,
then one line per task starting `- Decision: `, `- Blocked: `,
`- Active: ` or `- Done: ` in that order, without headings or closing
prose. Link task and session; give result, next action and priority.
Distinguish verified from reported.

If the role requires cards, read (doc 'questions): one authorization
per item, links defined this reply, choices ending with skip. Skipped
items return updated next status; never forward them.

Apply approved focus changes with
`(emacs-eval "(mentat--registry-organize '(\"ID\" ...) 'focus)")`, or
`'unfocus`. It returns the count changed; 0 means already in that state.
