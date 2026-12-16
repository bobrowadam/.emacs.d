Use this for a "what is too dangerous to merge" review of infrastructure,
deploy tooling, dev environments or dependency changes. The question is
blast radius: what the PR can damage outside the thing it adds. Mark each
finding merge-blocking or not, keep non-blocking ones brief, and don't
re-report risks the request lists as accepted.

1. List every file outside the new feature's own directories, such as
   lockfiles, shared Helm or Terraform values, local Dockerfiles, Taskfiles
   and build configs. These are where the PR reaches other teams.
2. Check CI early with `gh pr checks PR`: infra-check plans for each
   environment and manifest checks such as k8s-check already prove that
   shared Terraform and overlays still render.
3. Trace each shared touchpoint as below, then read the new tool's
   destructive paths (teardown, DROP, delete) for what scopes them.

Lockfiles: one added dependency can bump an existing hoisted copy for every
workspace. List changed versions with

    git diff origin/main...HEAD -- package-lock.json \
      | grep -E '^[-+]\s+"(node_modules/[^"]+|version)"'

and treat removed entries and `-"version"` lines as upgrades to shared
packages. For each, grep production Dockerfile CMDs and k8s `command:`
fields for the package: a dev-only tool that no production image runs is
low risk. Check the new version's license with `npm view PKG@VER license`.

Build configs with JSON patches, such as Skaffold profiles: patches apply in
order, so removals by array index must go from highest to lowest, and later
paths use the shifted indices. Recompute the list and confirm each patched
index names the intended entry. Check which other profiles auto-activate on
the same command, such as `activation: command: dev`, since they apply too.
Confirm the new profile replaces any shared hooks, such as a deploy hook
that deletes Jobs in the shared namespace.

Process-matching changes, such as `pgrep -f` or `pkill -f` patterns: grep
every launch line the pattern must still match; a narrowed pattern that
misses one leaves the old process running.

New environments beside existing ones, such as per-developer namespaces next
to PR previews: read every cleanup or sweep job that selects by the same
label or name prefix and decide what it does with the new kind. Check that
the new names cannot collide with existing ones across every derived
resource (namespace, database, queue, auth client, hostname), and that each
derived name fits its service's length limit, such as SQS's 80 characters.
Confirm teardown deletes only resources whose names carry the owner's own
identifier, and that it refuses a target owned by someone else before any
delete runs.

Secrets: check that shared credentials are stripped or overridden in every
workload, not only the main one. `env` entries override `envFrom`, and a
later `envFrom` source overrides an earlier one. Grep the rendered output
for kinds that don't receive the patches, such as CronJobs. List what the
tool writes to disk and whether the files are gitignored and free of
secret values.

Public exposure: a dev server behind an internet-facing ingress is a new
surface. Vite's default `server.fs.allow` is the workspace root, so a
monorepo image exposes every file copied into it under `/@fs/`. Check the
ALB security group and ingress auth before calling it private.

For live cluster facts, such as existing namespace labels or node labels,
use read-only `kubectl get` with the explicit context, and say in the
verification section that nothing was changed.
