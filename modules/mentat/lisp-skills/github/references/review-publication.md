Starting reviews: for each requested PR, check for an existing session with
(sessions:search-sessions "pull/N"), ignoring the coordinating session
itself, which matches because Bob pasted the URL there, then call (worktree:create-review
REPO N) and sessions:create on its directory with :parent, :reply T and
:subjects ("github-pr:OWNER/REPO#N"), and a handoff naming the PR, the
pinned SHA and the reporting rules.  Start several PRs from one lisp call
through a small helper, but define it in that same call: a defun in the
session package is gone after an extension reload, and the batch then
fails with an undefined function.  Re-review requests through
sessions:send need both :title and :status (:followup), or the send is
refused.  Mark the PRs' inbox items read in the same call.

When Bob asks what's unhandled, sweep both sources in one step:
(inbox:items :unread t) and gh pr list --search "review-requested:@me"
--json number,headRefOid.  Compare each listed head with the SHA its
session reviewed: a moved head needs a re-review, a PR without a session
needs a new review, and a reviewed PR missing from the list may be merged,
so check gh pr view N --json state and offer to clean up its session.

When Bob asks what needs his attention, list only the judgment calls, not
the findings to post: a verdict you would change (a reviewer's "approve"
over a Medium that reaches users on deploy, even behind an off flag),
product trade-offs or questions for the author, post-deploy steps nobody
tracks, unverified fixes on merged PRs, and sessions awaiting cleanup.
Give each one sentence of mechanism and the choice he must make.

Review findings: present completed findings locally in Bob's Emacs with
PRESENT-REVIEW, using paths and line numbers from inspected source.  Pass
:SPEAK T only when Bob asks for narration.  Presenting never submits
anything to GitHub.

Inline reviews: call SUBMIT-INLINE-REVIEW to send line comments together
with an approved decision, or NIL comments for a decision alone.  Publish only comments and a decision the user
authorized; approval does not merge the PR.  REVIEWED-COMMIT is the full SHA
actually reviewed.  Each comment is a plist (:path P :line N :body B
[:side "LEFT"|"RIGHT"]).  RIGHT, the default, uses new-file line
numbers and LEFT uses old-file line numbers, not diff positions.  Each
line must appear in the PR diff on that side; the helper refuses comments
outside it before posting anything.  If the head has changed, assess the
new commits before trying again; never replace the reviewed SHA just to
pass the check.  Never retry a submission after an error, timeout or
cancellation, because GitHub may have accepted it; inspect the PR's
reviews first.  When Bob says to approve a review report that has
findings, approve with each finding as an inline comment (severity,
problem, impact, suggested fix) on its anchored line, and put minor notes
that are not findings in the review body; a report without findings
gets a plain approval with no comments.  From a coordinating session,
delegate each such post to the PR's review session with sessions:send
(:title, :status :followup), naming the live head SHA and telling it not
to post if that differs from the SHA it reviewed: the review session
holds the findings and their diff anchors, and the coordinator only
cleans up after the review URL comes back.  For Bradwell reviews Bob has
given standing approval to publish a zero-finding approve verdict: when a
review session reports approve with no findings, submit the plain
approval at its reviewed SHA right away and call worktree:finish on its
session, without asking; a report with any finding, even one Low, waits
for Bob.  A review session with :reply T can send both a short verdict
message and its forwarded full report; act on whichever arrives first
and acknowledge the later one in one line, since the PR may already be
approved and its session gone.  Keep the review body to the
review itself: don't promise follow-up actions by Bob, such as reducing
or closing his PR, that he hasn't approved, because a published promise
commits him:

  (submit-inline-review "owner/repo" N "REVIEWED-SHA" "APPROVE" nil)

When Bob says he posted a
review himself or through another session, confirm it on GitHub with
gh api .../pulls/N/reviews, filtered to his login, before closing that
review's session and worktree: the review can land on a sibling PR or
not at all, so report the mismatch and keep the session until he
confirms.  Before reporting review status or posting a ready report,
or when Bob asks whether a PR was already approved, read gh pr view N
--json state,headRefOid,reviews filtered to the login from gh api user,
so "waiting on Bob" means no review of his is on GitHub, and
compare each PR's live head with its reviewed SHA; when it moved, git
fetch origin pull/N/head, read git log OLD..NEW, and ask the existing
review session to re-review that range: a merge from main can resolve
or reopen an overlap finding, so the old verdict no longer applies.
When a review's session is gone, find its saved transcript with
(sessions:search-sessions "pull/N" :include-unregistered t) and hand
that session_file path to a new review session, asking it to recheck
each earlier finding at the live head rather than review from scratch.
