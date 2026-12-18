# Starting, reaching and removing dev-mode environments

## Start and watch

- Run `task preview:dev NAME=x` as an owned kernel job with `:stream t`
  and `:notify '("Syncing into" "Deployments stabilized")`. `job-result`
  is NIL while it runs, so check progress with kubectl.
- The job never finishes: after deploying, it stays in `skaffold dev`
  watch mode. Name it as a watcher and say so, since Bob otherwise reads
  hours of runtime as a hang. Stopping it leaves the environment serving.
- Use `--context arn:aws:eks:us-east-1:334602726925:cluster/bradwell-dev-eks`.
  The namespace is printed as `preview-dev-OWNER-NAME--HASH`.
- A first run builds every image (about 15 minutes); cached reruns, 2–3.

## Reaching it

- Expect `/` 200 and `/api/chats/health` 401 without a token.
- If every `*.dev.gist.legal` host times out (curl 000) and resolves to a
  100.x address, Bob's Twingate session expired: ask him to sign in again.
  The ALB IP via `--resolve` gets the WAF's 403, proving only it is up.

## Remove

- `task preview:down NAME=x`. It does not stop the environment's
  `skaffold dev`; find it with `ps -axo pid,etime,command | grep 'skaffold
  dev -p dev-env'` and stop it, or it keeps watching a deleted namespace.
- Before removing others' environments, map each namespace to its branch
  and PR state; offer merged ones and ask Bob about open or PR-less ones.
- Run several `down`s as one kernel job, never a foreground call: each
  takes minutes, and a timeout cancels a `down` midway. Afterwards check
  that each namespace, database and queue is gone.
- Never edit `scripts/dev-env.sh` while an `up` or `down` from it runs:
  bash reads it as it executes. A half-done `down` can stop on an
  already-deleted queue on rerun; finish `cmd_down`'s remaining steps,
  such as the Cognito client and `.dev-env/NAMESPACE/`, by hand.
- To stop a process inside a pod, list `/proc/*/cmdline` and kill by
  PID: `pkill -f` in `kubectl exec sh -c` matches its own shell.
- Scaling to zero frees memory but not load balancer rules.
