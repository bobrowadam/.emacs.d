Status sweep, in order; batch independent reads into one Lisp call:

1. Unread inbox items, when the role asks for them:
   (inbox:items :unread t). The inbox skill exports no LIST function; a
   guessed name fails at read time and aborts the whole batched form.
2. Descendants via SESSIONS:LIST-CHILDREN, then
   (agent-orchestrator:latest-reply ID) for each. Don't filter
   LIST-SESSIONS by busy or recent activity instead: that pulls in other
   orchestrators' children and misses idle ones. Don't hand-roll a
   transcript reader; LATEST-REPLY already handles path lookup.
3. Tracker items in the current cycle, filtered by the tracker's
   active-cycle predicate rather than a remembered cycle number. Check the
   tracker skill's exported functions before calling a helper you
   recall; it may not exist. For Linear, (linear:assigned-issues :cycle t)
   returns Bob's active-cycle issues in every state; don't hand-write a
   GraphQL query for it. An empty cycle result means the lookup failed,
   not that the cycle is empty: rerun it through that helper before
   reporting the tracker as unrefreshed.
   Then reconcile states across all of Bob's open issues, not only the
   cycle: (linear:assigned-issues :state-types '("triage" "backlog"
   "unstarted" "started")). Put each mismatch on the card: Triage or Todo
   with a session, branch or PR → In Progress; In Progress or In Review
   whose PR merged and deployed → Done. Bob expects the report to catch
   these; a cycle-only sweep misses work started from Triage.
   Treat Urgent and High Todo issues with no session as waiting on Bob:
   name them with a one-line summary each, and offer on the card to start
   a session, asking whether it should investigate only or implement.
4. Bob's open and recently merged PRs, with checks and reviews. A PR
   from the last report that has left the open list merged or closed
   since: confirm with gh pr view N --json state,mergedAt, then check
   the main-branch deploy runs for its merge commit. If it is live but
   its issue still shows In Review, ask on the card whether to mark it
   Done and clean up its session and worktree. When a closed PR was
   replaced by another, check that the replacement still carries every
   dependency the old one added, such as a logger an alert rule reads.
   When a child said a kernel job is watching for an event, such as
   another PR merging, read (mentat-kernel:job-result "job-N"): a
   finished job does not start its session's turn, so the follow-up can
   sit undone in an idle session. If the event happened, tell the child
   to carry out the steps it listed.
5. The reminders file and (sessions:reminders).
   For a reminder that points to a review or follow-up session, read that
   session's LATEST-REPLY: the work is often done, so ask whether to mark
   it DONE instead of reporting it overdue.
6. The previous status card and Bob's answers to it, so skipped and
   unanswered questions come back. After compaction, find them with
   (nth-value 1 (ledger:retrieve "the last status report questions card
   and Bob's answers")); keyword LEDGER:SEARCH rarely matches card JSON.
   Re-ask skipped items. Don't re-ask items Bob answered "I'll decide in
   the session"; list them in prose unless that session's state changed.
7. Write the report in the row format at the end of this file.

Unqualified status, report, and start report mean a read-only report on every
registered sub-session's task, not just the last topic. Walk
SESSIONS:LIST-CHILDREN recursively from the orchestrator, including idle and
closed descendants. Do not substitute LIST-SESSIONS :DIRECTORY for the main
checkout: it matches that exact directory and misses sessions in worktrees.
Check bounded transcript reads and verify task state
against the backlog, branch, or tracker when applicable. Report completed
tasks briefly and highlight open work and blockers. A named subject or
check again limits the report to that subject. Omit unrelated history and
the orchestrator. Do not display buffers or
move Bob's point. When you need a known session's transcript path, take
SESSION_FILE from (sessions:read-transcript id :max-records 1), rather than
inferring it from one Pi profile's storage directory: Mentat sessions can
be recorded under different Pi agent directories. Do not glob those
directories in the shell: their names begin with `--`, so `ls` parses the
matches as options and finds nothing. For a child's latest
reply, call (agent-orchestrator:latest-reply ID); SEARCH-TRANSCRIPT needs a
query and READ-TRANSCRIPT reads forward only. Cycle issues are often owned
by sessions that are not registered children; take their IDs from earlier
session references and read them the same way.

A status also covers scheduled follow-ups: list open, due or overdue
TODOs in Bob's reminders file (its location is in his global AGENTS.md)
that belong to the focus, plus (sessions:reminders). A tracker and session
sweep misses one-off actions, such as reverting a temporary production
setting, that live only there. Before proposing such an action, read the
current value read-only; it may already be done or changed.

When Bob answers a reminder question, edit that entry in place, after
checking its Emacs buffer has no unsaved changes. Mark handled ones DONE
with a CLOSED stamp and state log. For "remind me", move the existing
SCHEDULED date to the next working morning rather than adding a duplicate
entry. When you start a session for a reminder, add its session ID to the
entry once CREATE returns, so the next status links it.

Compare current tracker items with the session registry by issue ID. Respect
Bob's project, assignee, and cycle boundaries. A missing live buffer does not
mean an issue has no session. Before calling an issue untouched, search
teammates' recent merged and open PRs for its area: a colleague's work often
covers it under another issue. Flag issues without a suitable session,
conflicting issue and session states, and work blocked on review, validation,
or a decision. Use evidence such as a failed check or unfinished next step.
Elapsed time and closed status do not establish that a task is stuck.

Verify current PR commits, approvals, unresolved threads, and checks where
they affect readiness. An approval or successful check for an older commit
does not establish current readiness. Check mergeable too: GitHub runs no
pull_request workflows while a PR conflicts, so an empty check list on a
conflicting head means no CI ran, not that nothing failed. Read an
approving review's inline comments before calling a PR ready: an approval
can still carry blocking findings. Distinguish session reports from facts
you verified. Before relaying an impact verdict such as only two errors,
check that each count has its total, rate and affected user path; if not,
ask the session for them first, because a bare count cannot show the
impact is small. Correct earlier reports when evidence changes. Classify failed
lookups before retrying. Do not silently replace registered helpers.

When Bob asks you to poll your children for status, take the recipients from
(sessions:list-children (mentat-kernel:session-id)). It covers closed
registered children too. SEND each one a short request and don't resume
them first, because SEND resumes a closed recipient itself and queues for
a busy one. Children that were killed or cleaned up are unregistered and
can't receive messages. Name the ones that still have unfinished work as
gone, and offer to start a new session, instead of probing old IDs.

For one task, use concise prose. For multiple tasks, start the reply with
`Status report` alone on the first line. Give each task one short line
starting with exactly `- Decision: `, `- Blocked: `, `- Active: ` or
`- Done: `, in that order. Omit empty groups. Don't add headings, wrapped
lines or closing prose: one unrecognized row disables the whole status card.
This holds for repeat statuses too: express "waiting on Bob" as Decision
rows and lesser items as Active rows, never as sections.
Link the descriptive task title and session. Distinguish session activity
from task state. Give the latest result, any uncertainty and the next action
in the same row. Put a recommended priority in the relevant decision row.
Reserve history and evidence for follow-up.

When the role asks for a questions card instead of rows, read
(doc 'questions) first. Ask one decision per item in a short line. Name
what Bob would authorize, not the implementation steps. Use one or two
short sentences in `detail` for the purpose, current state and reason to
act. Keep only facts that could change the answer. Don't repeat the item
in prose or rely on link summaries: the card shows compact inline links.
Use short, distinct choices that make the scope of approval clear.

In `links`, use session:ID for the session and ref:ID for the issue or PR,
never a raw GitHub or Linear URL. Define every target in mentat-refs in
this reply, even if used earlier, with a brief, current summary. End every
question's choices with "skip": a skipped or unanswered question stays
open, is forwarded nowhere, and returns in the next status updated to the
item's current state.
