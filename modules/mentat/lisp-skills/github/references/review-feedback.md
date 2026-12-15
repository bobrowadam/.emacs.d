Feedback on Bob's PRs: read inline comments with gh api
repos/OWNER/REPO/pulls/N/comments --paginate before planning fixes, merging
or reporting readiness, because gh pr view shows only review bodies and a
reviewer may add a second review minutes after the first.  An approval that
arrives with open critical comments on the same head is not merge-ready;
hold and report.  Before merging or reporting readiness, match every
top-level reviewer comment ID to a verdict and a reply: comments triaged
one inbox review at a time let a thread from another review go unread
until after approval.  Push fixes as a new commit rather than amending the
reviewed one, so reviewers can see what changed.  When the approval still
counts after the fix push, Bob does not want a re-review request: once
every comment is fixed and verified, rebase on main if he asks, rerun the
affected tests, push, reply on each thread with its fix and the commit,
and submit through merge-deploy.  When the reviewer only commented,
the PR still needs their approval and their request dropped when they
reviewed: after the fix reply, offer to re-request them with gh pr edit PR
--add-reviewer LOGIN, which Bob approves.  Merge only when every comment is fixed;
hold and report any left open.  When a reviewer shows
that tests miss a mutation, apply each mutation to a copy, rerun the new
tests, and restore the file, so the fix is proven to catch it.  When a
fix replaces an implementation, such as reading data directly instead of
through a service, Bob wants this order: first show the new path gives
the old one's results on real local data, then make the change, then run
a short sanity test of the feature on the local stack, then reply on the
thread with that evidence; passing unit tests alone don't show the swap
preserved behavior.

Ask before replying on the comment threads. Once authorized, recheck the
head and post each reply under the original top-level comment:

    gh api --method POST repos/OWNER/REPO/pulls/N/comments/ID/replies -f body="$reply" --jq '[.in_reply_to_id,.html_url]'

Re-read the paginated comments and match each `in_reply_to_id` to the
intended root ID. Check for new feedback and missing replies before
submitting. A batch can succeed only in part, and replying does not mark
a thread resolved.

When a reviewer's fix adds handling for a failure path, such as a fallback,
deploy ordering or a longer timeout, measure how often that path runs in
prod (logs or read-only queries) before proposing it, and report the
count: Bob adds complexity only for paths that occur, and frequencies
change when the PR itself moves a threshold.  Likewise time a suggested
performance fix, such as caching a query, on the largest real local data
before adopting it, and drop it when the saving is negligible.  When a
reviewer's concern about load or size can't be measured before release,
such as repeated calls or large results in a new tool, Bob prefers to
ship with the existing cap, add log fields that measure it, and reply
that the fix follows if production data shows the problem.  Before
declining a suggestion because of another mechanism, check that the
mechanism runs in that case: a safeguard that triggers only past a
threshold does not answer a concern below it.  When
triaging review comments, give each one as the reviewer's point in plain
words, the concrete risk it addresses, then the verdict and why: Bob
asks for each of these when the reply gives only a verdict.
