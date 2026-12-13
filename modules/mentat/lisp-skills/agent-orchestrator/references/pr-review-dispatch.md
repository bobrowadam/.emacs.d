# Dispatching a PR review session

Use this recipe when Bob asks to review a PR. Keep it here instead of
rebuilding the handoff from the ledger each time.

1. Read the PR's header in one call:
   `gh pr view N --json number,author,title,headRefOid,additions,deletions,changedFiles,isDraft,state,body`.
   Use the full head SHA, size and the first part of the body to write the
   handoff.
2. Create the pinned worktree and the child session in a single Lisp form:

   ```lisp
   (let* ((wt (worktree:create-review REPO N))
          (dir (mentat-http:jget wt "directory"))
          (sha (mentat-http:jget wt "sha")))
     (mentat-http:jget
      (sessions:create dir
       :parent (mentat-kernel:session-id)
       :name "Review PR #N"
       :model "claude-bridge/claude-opus-5-5"
       :subjects '("github-pr:OWNER/REPO#N")
       :reply t
       :handoff PROMPT)
      "session_id"))
   ```

   A sub-session is `sessions:create` with `:parent`, inheriting the parent's profile. Pass the prompt as
   `:handoff`, not `:prompt`: only a handoff carries the reply route the
   review needs to message the orchestrator. Build PROMPT from `sha`.
   The form returns the session ID directly, so you don't need to look it
   up in `sessions:list-children`. For several PRs, loop this form, one
   worktree and session per PR, then mark their inbox review requests read.
3. Write `PROMPT` in this order:
   - The PR number, author, a one-line description of the change, and its
     size. Then say that the checkout is detached and pinned to the full
     head SHA.
   - For a stacked PR (`baseRefName` is not the default branch), name the
     base branch and say to review only this PR's diff against it: the
     parent PR's changes otherwise show up as findings twice.
   - PR-specific risks for the reviewer to check. Examples are related open
     or merged PRs in the same area, migration safety, authorization on
     write paths, and stale product copy that it should flag without
     editing. Base these on the PR body, not on guesses.
   - For a PR that deliberately trims a prompt or tool descriptions, give
     it the eval evidence: the eval-case note, which dropped rules were
     already tested and passed, and the rule to flag a dropped rule only
     with a concrete consequence the model can't infer. Without that
     history it treats every removed rule as a regression and pushes
     back toward the verbose guidance the PR removed.
   - Tell it to follow the repo's review skill for the format and for what
     counts as a finding. For large PRs, add "split with review-workers if
     the slices are meaningfully separable".
   - Tell it to name the full reviewed SHA and confirm that the live head
     still matches before reporting.
   - Tell it to link each finding as a permalink at the reviewed SHA,
     anchored on new-file lines.
   - Tell it to run validation as kernel jobs, not subagents.
   - Tell it to put the full report in its own final reply, then send one
     peer message to the orchestrator. The message contains only the
     verdict, the finding counts by severity, and any decision Bob must
     make.
   - List the actions it must not take: posting to GitHub, changing code,
     committing, pushing, merging, deploying, writing to the tracker, or
     cleaning up.
4. Reply to Bob with the session link, the pinned short SHA, a one-sentence
   summary of the PR, and the risks you asked the session to check.
5. After Bob approves, send the session a message telling it to confirm the
   head and post the review. Then call `worktree:finish` on the session.
   This queues the cleanup until the session is idle.
   `finish` returns the cleanup result directly when nothing blocks it.
   Read that result instead of calling it again: a second call errors
   because the worktree is already gone.

## Status refresh

For each tracked PR, read `state`, `headRefOid` and Bob's reviews in one
`gh pr view` call, then run
`gh pr list --search "review-requested:@me"` to find new requests.
- Merged, or Bob's review posted at the reviewed SHA: call `worktree:finish`.
- Open, and the head moved past the reviewed SHA: send the existing
  session a re-review request naming the old and new SHAs. A report on an
  older head no longer supports its verdict, and starting a second
  session would duplicate the review.
- New request with no session: dispatch it as above when Bob asked for
  reviews, and mark its inbox item read.
