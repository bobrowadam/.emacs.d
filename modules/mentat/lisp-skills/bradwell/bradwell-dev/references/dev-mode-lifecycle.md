# Starting, reaching and removing dev-mode environments

## Start and watch

- Run `task preview:dev NAME=x` as an owned kernel job with `:stream t`
  and `:notify '("Syncing into" "Deployments stabilized")`. `job-result`
  is NIL while it runs, so check progress with kubectl.
- The job never finishes: after deploying, it stays in `skaffold dev`
  watch mode to sync edits. Name it as a watcher and say so when
  reporting, since Bob otherwise reads hours of runtime as a hang. Stop it
  when edits no longer need syncing; the environment keeps serving.
- Use the ARN context, never minikube's:
  `--context arn:aws:eks:us-east-1:334602726925:cluster/bradwell-dev-eks`.
  The namespace is printed as `preview-dev-OWNER-NAME--HASH`.
- A first run builds every image, about 15 minutes; cached reruns take 2–3.

## Reaching it

- Expect `/` 200 and `/api/chats/health` 401 without a token.
- If every `*.dev.gist.legal` host times out (curl 000) and resolves to a
  100.x address, Bob's Twingate session expired: ask him to sign in again.
  Curling the ALB IP with `--resolve` returns 403 from the WAF, which only
  shows the ALB is up.

## Remove

- `task preview:down NAME=x`. It does not stop the environment's
  `skaffold dev`; find it with `ps -axo pid,etime,command | grep 'skaffold
  dev -p dev-env'` and stop it, or it keeps watching a deleted namespace.
- Never edit `scripts/dev-env.sh` while an `up` or `down` from it runs:
  bash reads the script as it executes, so the run fails partway. A
  rerun of `down` can then stop on an already-deleted queue; read
  `cmd_down` and finish its remaining steps, such as the Cognito client
  and the `.dev-env/NAMESPACE/` state directory, by hand.
- Scaling to zero frees memory but not load balancer rules.
