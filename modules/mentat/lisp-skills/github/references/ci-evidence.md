# Verify test coverage and compare Terraform plans

Use gh run list --commit FULL_SHA, then run jobs and steps. Run from checkout or specify
repo. Check full job name, changed filenames, actual PASS and skip counts in logs. Separate
local results from CI. Green workflows can skip jobs. Find comparable base job, or recent
merged PR touching same paths if PR-only. Match environment.

Read infra-check plan logs at SHA, not just validate; strip ANSI, inspect errors and file
lines across instances. Compare addresses, actions and attributes, not totals. Distinguish
preexisting drift from what deploy applies. Check detect-deploy-changes paths include
external files Terraform reads.
