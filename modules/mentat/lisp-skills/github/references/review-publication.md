Review findings: present completed findings locally in Bob's Emacs with
PRESENT-REVIEW, using paths and line numbers from inspected source.  Pass
:SPEAK T only when Bob asks for narration.  Presenting never submits
anything to GitHub.

Inline reviews: call SUBMIT-INLINE-REVIEW to send line comments together
with an approved decision.  Publish only comments and a decision the user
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
gets a plain approval with no comments, posted with gh pr review
--approve behind the open-and-head-SHA check, since SUBMIT-INLINE-REVIEW
refuses an empty comment list:

  read -r st head < <(gh pr view N --json state,headRefOid \
    -q '"\(.state) \(.headRefOid)"')
  [ "$st" = OPEN ] && [ "$head" = REVIEWED-SHA ] && gh pr review N --approve
  When Bob says he posted a
review himself or through another session, confirm it on GitHub with
gh api .../pulls/N/reviews, filtered to his login, before closing that
review's session and worktree: the review can land on a sibling PR or
not at all, so report the mismatch and keep the session until he
confirms.  Before reporting review status or posting a ready report,
compare each PR's live head with its reviewed SHA; when it moved, git
fetch origin pull/N/head, read git log OLD..NEW, and ask the existing
review session to re-review that range: a merge from main can resolve
or reopen an overlap finding, so the old verdict no longer applies.
When a review's session is gone, find its saved transcript with
(sessions:search-sessions "pull/N" :include-unregistered t) and hand
that session_file path to a new review session, asking it to recheck
each earlier finding at the live head rather than review from scratch.
