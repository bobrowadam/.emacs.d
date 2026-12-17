# Read before changing a service's SSM config

- Each service's settings are one SecureString JSON parameter, such as
  /bradwell/ENV/whatsapp-assistant/config. List its keys with
  get-parameter --with-decryption piped to python3 -I that prints only the
  sorted key names, so secret values never reach the output.
- Changing a key needs Bob's approval. Read the parameter into a private
  temp directory (mktemp -d, umask 077), merge the one key with python3 -I,
  write a put-parameter input file with Type SecureString and Overwrite
  true, and pass it as --cli-input-json file://PATH, because a value in the
  command arguments lands in shell history and process listings. Delete the
  directory, then list the keys again to verify.
- A new value is not live when SSM changes. An ExternalSecret copies the
  parameter into a Kubernetes Secret every hour (refreshInterval: 1h), and
  pods read it as environment variables only at startup, so a change also
  needs a sync and a rollout restart or the next deploy. Check the overlay
  for the ExternalSecret on origin/main after git fetch (git ls-tree
  --name-only origin/main k8s/overlays/ENV/), not in the working tree,
  because a task worktree often lags main; an environment may have the
  parameter without one.
- Before setting a key that turns on new code, check the code is deployed:
  the PR's merge commit must be an ancestor (git merge-base --is-ancestor)
  of the headSha of the last successful \"Build and Deploy Services (ENV)\"
  run in gh run list --branch main.
