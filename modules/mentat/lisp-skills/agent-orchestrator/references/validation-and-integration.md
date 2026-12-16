For a local merge-status report, start with `git branch --no-merged main`,
then check plausible candidates with
`git log --right-only --cherry-pick --no-merges --oneline main...BRANCH`.
An unmerged ref can contain patches already landed under other commits;
check the integration commit or resulting diff if work was squashed.
Match the task's validation report to the candidate tip and use the dry
merge below. Report what is ready, what still needs checks or a decision,
and what already landed; a clean dry merge proves only that Git can combine
the trees.

For latency comparisons, select by the duration of the operation being
changed, not the whole turn. Split by scope and workload size. Give the
sample count for each group: a shift toward cheap requests can lower the
overall p90 without improving slow requests.

Get approval before production replay. Keep it read-only, one request at
a time, with strict timeouts. For dev replay, use only inputs safe to send
to the dev tools and providers. Match the original filters, permissions,
jurisdiction and available tools. Record original duration, replayed
baseline and variants separately. Compare variants to the replayed
baseline; if it no longer reproduces the delay, don't credit the change.

If every variant times out, stop tuning the limit. Ask for cumulative
timings through successive stages of one slow case: limiting matches may
leave the same number of rows to fetch and rank. Separate database timeouts
from caller cancellations: a fixed wait can hide the actual query duration.
Without baseline results, report overlap as unknown. Matching every search
term measures coverage, not relevance. For tool budgets, check the calls
actually made and whether the answer's sources support it: a one-round
limit can prevent a fallback even when both tools were offered. Count a
variant's speedup only on cases it answered: one that gives up early looks
fast.

Before limiting a per-request setting to some clients, check which clients
send it, such as by grepping the client code for the field: a picker
shared by several surfaces is easy to mistake for a web-only one.

Before reporting a PR ready for review, remove the aids added for local
hand testing, such as dev-only buttons, inline timings and local-only
toggles: they are committed alongside the feature and outlive the testing.
Rewrite the description to match current behavior and state what changes
in production on merge versus what stays behind dev-only gates.

Before recommending another robustness fix for a mechanism that keeps
failing, check what its failures were. If none came from the risk the
mechanism guards against, and all came from the mechanism itself, propose
simplifying or removing it instead, and compare it with the reference
design Bob cites; each added fix otherwise grows the machinery that fails.

When Bob forwards an approved PR to merge, hand it to the session that
owns the PR if it is still registered; it may already have queued the PR
and started a watch, so a second watch duplicates reports. If the owner
is no longer registered, call MERGE-DEPLOY:INSPECT-PULL before SUBMIT:
the PR may already be queued or merged, and then only WATCH remains.
Whoever submits, compare the live head from INSPECT-PULL with the SHA
Bob approved from the child's report: children can push after
reporting. If it moved, read `git diff -w OLD NEW` and its CI; submit
only a small in-scope change with green CI and name the new SHA and
change to Bob, otherwise ask him to approve the new head.

When a task branch contains both ready changes and unfinished follow-up,
ask the task session for a separate integration branch from current main
with only the ready commits. Verify and validate that exact branch; this
lets ready work land without altering the checkout still in use.

Before accepting a bug fix, verify that its regression fixture fails on
Bob's actual case at the baseline, not just a nearby edge case. For a
standalone ERT regression, run `make test MENTAT_TESTS=/absolute/path/to/test.el`
from the baseline checkout with the candidate test file. This compiles the
old implementation without copying the test onto main. Confirm the expected
assertion fails, not a missing fixture, helper, or dependency. In sharded
ERT output, check `All shards:` and the named `FAILED` line, not the last
`Ran` line: a passing shard can finish after the failure. For a compact
index, use `cut -c1-160 | grep -E '^[[:space:]]*FAILED|^All shards:'`
on the captured log; broad matches on `:form` can dump compiled closures.
Keep the original exit status and read the failing assertion in the log.

Check the
inputs that determine behavior: for project grouping, a linked worktree
and an independent clone inside the same project can share a parent path
but have different Git identities. After activation, verify one affected
real entry read-only when available, without changing Bob's view. For a
transcript UI fix, verify that a saved entry still opens the corrected view,
not just a freshly generated result: old cards may have retained their
original actions. When Bob asks how to see it, confirm activation first,
then name the exact control to reopen the entry and whether a rerun is needed.

For a Mentat merge into local main that Bob or your role approves, read
(doc 'mentat-checks). Use `git merge-tree --write-tree main BRANCH` to check
for integration conflicts when reporting readiness or when main has advanced
since validation. Branch tests do not detect these conflicts, and this check
leaves refs, index and working tree untouched. For an approved merge, send
any conflict back to the task worktree.
Before merging changed Elisp, confirm the task ran the strict changed-file
check on the integration tip: `make check` can pass with warnings that the
settle check treats as errors. When reproducing with `scripts/check-changed`,
pass newline-separated paths in MENTAT_CHANGED_FILES and verify the expected
files were actually compiled; a space-separated list can exit 0 without
checking anything.
If changed Elisp alters records held in live Emacs, have the task run
`make check-reload RELOAD_BASE=<current main revision>` before reporting
readiness: fresh-start tests can pass while a changed structure layout
blocks hot reload. If hot reload is required, keep the live struct layout
and use existing side metadata patterns where appropriate. Recheck the
exact old-to-new transition in an isolated checkout. If a restart is
required, agree on the rollout rather than bypassing the reload guard.
If `check-reload` passes ERT but fails at `rmdir`, inspect the temporary
`--init-directory` named in the error. Have the task isolate the leftover
writes in the fixture, not weaken the cleanup trap. For `mentat/session-index`,
bind `mentat-open-session-index-directory` to a fresh temporary directory
and delete it in `unwind-protect`: even reading a transcript can cache its
index. Rerun against the same base and verify the exit status.
`check-reload` also loads test/mentat-registry-test.el and
test/mentat-inbox-test.el, so have a task that changes those tests run it
before reporting readiness: `make check` misses leftover writes there.
Run `scripts/check-changed` as `sh scripts/check-changed elisp`, as
.mentat/checks does; the file is not executable.
After merging a kernel skill's documentation change, read the live
(doc 'NAME): a lone backslash in a Lisp string escapes the next
character, so `\n` in the source renders as `n`; write `\\n` instead.
Once ready, call (mentat-checks:merge "branch") from main.
Use its validation, activation, and cleanup report instead of doing those
steps by hand. MERGE removes the branch's worktree and closes its sessions,
so for a standing session that should keep its worktree, such as a
designated UI-glitch owner, point a new local branch at the verified tip
and merge that instead. Do not move the owner out with
SESSIONS:CHANGE-DIRECTORY to dodge cleanup: the move can save its transcript
under a different profile's session directory. Then send the owner the result, because it cannot
see the merge under its own branch name and may ask for it again. Before
any requested merge, check `git merge-base --is-ancestor TIP main`; if the
tip is already merged, skip the merge but still verify cleanup. Ancestry
proves integration, not that the task session and checkout are gone.
For a change that spans the Pi extension and Lisp kernel, pin independent
acceptance to the candidate commit. Exercise the normal trigger through to
its observable result in isolated runtime state; component tests or a direct
call to the handler can miss scheduling and delivery. If hosted model auth
is unavailable, script only the model's responses at a loopback endpoint;
keep the real runtime, triggers, tools and persistence. Verify durable
results and report model judgment separately: scripted responses prove the
workflow, not whether a hosted model chooses the right action. Before merging, check
whether the new kernel can serve still-running Pi processes, because the
merge activates kernel changes but does not restart Pi. If mixed versions
are unsafe, agree on a coordinated rollout first. Report any Pi reload as
pending Bob's separate approval.
When a merged feature also needs a change in Bob's Emacs config, such as
bob-mentat.el, check the new value with EMACS-EVAL before calling it live,
even after Bob reloads his init file: that reload does not reread an
already-loaded module (see the emacs-packages skill).
