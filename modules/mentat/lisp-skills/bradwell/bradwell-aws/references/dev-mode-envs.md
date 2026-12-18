# Read before deleting someone's dev-mode environment

## Choose what to delete
- List namespaces labeled bradwell.ai/dev-env=true with their owner
  label, and map each branch to its PR state. Environments whose PR is
  merged are safe to delete once Bob approves. Ask first about open PRs
  and branches with no PR.

## Delete
- scripts/dev-env.sh down takes the owner from your SSO session, so it
  cannot reach another owner's environment. Instead, from a checkout of
  main, source the script's functions and call delete_env:
  bash -c 'set -euo pipefail; source <(sed "/^case /,\$d"
  scripts/dev-env.sh); resolve_cluster; ensure_kube_context;
  for NAMESPACE in NS...; do SLUG=${NAMESPACE#preview-};
  DB_NAME=env_${SLUG//-/_}; delete_env; done'
- Run it in start-job, not a foreground call. Deleting a namespace can
  take more than 10 minutes, and a cancelled run leaves the database,
  SQS queues and Cognito client behind.
- delete_env is idempotent, so run it again for any environment whose
  delete was cut off. A namespace that has disappeared does not mean its
  other resources are gone.
- After a batch delete, check every environment's log for its Cognito
  [delete] line. A dropped API connection or an SSO token that expires
  during a long run stops that environment's cleanup, and the loop goes
  on. For your own environments, rerun scripts/dev-env.sh down NAME.
