If a SESSIONS:SEND times out, look for the recipient in (sessions:outbox)
before resending: a call blocked behind Emacs, such as an unanswered
authinfo passphrase prompt, may or may not have queued it. Resend from
START-JOB so a blocked call cannot stall the turn.

For a missing reply, first check whether one was requested: the
handoff's mentat-peer-message details carry replyRequired, and the
sender's Created row shows "no reply" if none was requested. In that
case, read the final answer from the recipient's transcript instead of
resending.  Otherwise check (sessions:message-status message-id) and the
recipient's busy state. Delivered means the prompt arrived, not that the
work ran. Find the exact handoff with (sessions:search-transcript id
message-id) without a role filter; peer messages can lack a user role.
Read forward from its line with SESSIONS:READ-TRANSCRIPT through the final
response, paging past long tool results. If the final reply only confirms
prior findings, recover the earlier assistant report in that same run:
search for a distinctive term with (sessions:search-transcript id term
:role "assistant"), then read around the matching line. Check later messages
for revisions before reporting the diagnosis or asking for a rerun.
If compaction intervened, compare
the resumed task and checkout with the handoff: a report about an earlier
commit is not a reply to the new assignment. Distinguish lost task context
from failed delivery before recommending a retry.

When a session's run ends with no final response, including a "run ended
without a complete final response" notice for a SEND, read the end of that
run in its transcript before resending: LATEST-REPLY shows only the last
complete answer, so an error, abort or partial progress is invisible there,
and a blind resend repeats or discards that work. The quickest check is
the stopReason and errorMessage of the last assistant records in its
session_file (from SESSIONS:READ-TRANSCRIPT). A provider error such as a
usage limit or a content or safety filter recurs on the same provider, so
do not nudge the same session to retry. Check its worktree for edits and
commits (git status and log main..HEAD). SESSIONS:KILL it, which leaves
the worktree, and recreate it in the same worktree with :MODEL from a
different provider; same-provider fallbacks share the exhausted quota and
the same filter. With no edits, reuse the handoff. With uncommitted edits,
pass the old transcript path and ask it to review the diff and finish,
not restart. For work outside a worktree, such as a crash investigation,
create the new child in the relevant repository the same way. Tell
Bob when a profile's default and quota fallback share one provider.

A merge's cleanup closes the task session and removes its registration
with the worktree, so SEND, CHANGE-DIRECTORY and SET-PARENT fail with "No
registered Mentat session" and its session: links stop opening. To continue
that work, find its transcript with
find ~/.pi -name '*SESSION_ID*.jsonl', create a new child in a fresh
worktree, and pass the transcript path in the handoff for the earlier
reasoning. Do not resume merged sessions only to recover their findings;
read the transcript instead.
A "Session message ... failed: No registered Mentat session" notice can
also arrive after the merge for the original handoff. If the child had
already reported and its work merged, the notice is stale: say so in one
line and do not resend or recreate the task.

When Bob answers an earlier question, recheck the PR or issue before
acting: it may have merged or moved since. Look up an earlier decision
across sessions, not only in this one's ledger, because it is often made in
another orchestrator or task session: find candidates with
SESSIONS:SEARCH-SESSIONS, read Bob's own words there with SEARCH-TRANSCRIPT
:ROLE "user", then read (doc 'ledger) and pass the session file to
LEDGER:RETRIEVE with a focused query. Say when the decision rested on an
assumption rather than evidence.

When Bob asks to take over and close another orchestrator, request its final
handoff with SESSIONS:SEND :REPLY T. Ask for open work, decisions, pending
reminders, local changes and next steps. Check (sessions:list-children old)
against the handoff. Move each approved direct child with
(sessions:set-parent child (mentat-kernel:session-id)); its subtree follows.
Verify the new parent's list and recheck the old list before SESSIONS:KILL:
killing a parent also kills non-durable descendants. Wait for the handoff
and resolve any remaining children or reminders before closing. Verify the
returned killed_session_ids contains only the intended session.

When restoring lost parent links, compare SESSIONS:LIST-CHILDREN with the
last good registry or recorded child lists. If those are incomplete, use
creator IDs only to find candidates: a creator can start an independent
session, and a child can later move or detach. Verify each edge in the
parent's transcript with the creation call and matching receipt, and check
for later reparenting evidence. When Bob asks for restoration, use
SESSIONS:SET-PARENT only for verified, registered children with missing
links. Leave conflicting links and ambiguous candidates alone; parentage
can affect cascading cleanup. Re-list each parent's children and report
what was restored separately from what could not be reconstructed.
