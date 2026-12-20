# Verify test coverage and compare Terraform plans

Use gh run list --commit FULL_SHA, then run jobs and steps. Run from checkout or specify
repo. Check full job name, changed filenames, actual PASS and skip counts in logs. Separate
local results from CI. Green workflows can skip jobs. Find comparable base job, or recent
merged PR touching same paths if PR-only. Match environment.

For a green lint job, verify the target path reached the linter in `gh run view
--job ID --log`: a successful step can have zero inputs. At the run SHA, check
both the job's workspace condition and the changed-file globs. Test a change
outside all workspaces on its own; unrelated changes can mask a skipped job.
Before widening coverage, run the proposed filter over tracked files with the
repo's Biome (`check --reporter=json --max-diagnostics=none`). Report errors
by rule and distinct file separately from warnings and out-of-scope files.

Read infra-check plan logs at SHA, not just validate; strip ANSI, inspect errors and file
lines across instances. Compare addresses, actions and attributes, not totals. Distinguish
preexisting drift from what deploy applies. Check detect-deploy-changes paths include
external files Terraform reads.
