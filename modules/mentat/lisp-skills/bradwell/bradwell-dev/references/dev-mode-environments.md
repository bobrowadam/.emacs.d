# Dev-mode environments on dev EKS

`task preview:dev NAME=x` runs a branch on dev EKS with Skaffold syncing
edits. The repository's local-dev skill covers the commands; this file
covers running one from Mentat and the shared limits it can break.

## Start and watch

- Run it as an owned kernel job, so Bob can keep working:
  `(start-job "task preview:dev NAME=x" (lambda () (run-command '("task" "preview:dev" "NAME=x") :stream t)) :notify '("Syncing into" "Deployments stabilized"))`.
  `job-result` returns NIL while the job runs, so check progress with
  kubectl instead.
- Use the ARN context, never minikube's:
  `kubectl --context arn:aws:eks:us-east-1:334602726925:cluster/bradwell-dev-eks -n NAMESPACE get pods`.
  The namespace is printed as `preview-dev-OWNER-NAME--HASH`.
- A first run builds every image locally, which takes about 15 minutes;
  reruns with cached images take 2–3.
- Delete a temporary environment with `task preview:down NAME=x`.
  Scaling its deployments to zero frees memory but not its ALB rules.

## Check shared capacity before adding an environment

Both limits are shared with other developers, and the ALB one with shared
dev itself, so check them before starting an extra environment.

- **Node memory.** Preview pods run only on nodes labelled
  `workload=preview`. An environment requests about 6 GiB. Check
  `kubectl describe nodes -l workload=preview | grep -E '^Name:|memory +[0-9]'`;
  pods stay Pending when requests are full, because the group has no
  autoscaler.
- **ALB rules.** Every dev-mode environment, PR preview and shared dev's
  `bradwell` ingresses join the ALB group `main-group`, whose quota is 100
  rules (L-7EED9B64, adjustable). Shared dev uses about 28 and each
  environment 17 path rules. Count them with
  `kubectl get ingress -A -o json | jq -r '.items[] | select(.metadata.annotations["alb.ingress.kubernetes.io/group.name"]=="main-group") | [.metadata.namespace, ([.spec.rules[]?.http.paths[]?]|length)] | @tsv'`.
  Going over makes the controller fail every ingress in the group with
  FailedDeployModel "too many attached", including shared dev's, until an
  environment is removed.
- **Disk.** Read node disk and image use from
  `kubectl get --raw /api/v1/nodes/NODE/proxy/stats/summary`
  (`.node.fs`, `.node.runtime.imageFs`).

Measure an environment's real use with `kubectl top pods -n NAMESPACE`
before sizing nodes: some requests sit far below use.
