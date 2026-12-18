# Dev-mode environments on dev EKS

`task preview:dev NAME=x` runs a branch on dev EKS with Skaffold sync.

Before starting, reaching or removing one, read
(doc 'bradwell-dev "dev-mode-lifecycle").

## Check shared capacity before adding an environment

- **Node memory.** Preview pods run only on `workload=preview` nodes, with
  no autoscaler, so pods stay Pending when requests are full. Check
  `kubectl describe nodes -l workload=preview | grep -E '^Name:|memory +[0-9]'`.
- **ALB.** Previews join the ALB group `preview-group`. Each ALB allows
  100 rules (adjustable) and 100 target groups (not adjustable); count with `aws elbv2 describe-rules` and
  `describe-target-groups`. Going over fails
  every ingress in the group with FailedDeployModel "too many attached".
  Each environment's Envoy router (`k8s/overlays/dev-env/router.yaml`)
  uses one rule and one target group.
- **Disk.** Read `kubectl get --raw /api/v1/nodes/NODE/proxy/stats/summary`
  (`.node.fs`, `.node.runtime.imageFs`).

Size nodes from `kubectl top pods -n NAMESPACE`, not requests.

## Load tests and watch-command changes

- Create test environments from a `main` worktree in start-job: per
  NAME, `dev-env.sh up`, source its env file, ECR login, `dev-env.sh
  migrate`, then `skaffold run -p dev-env` with the task's flags, not
  the task's attached `skaffold dev`.
- Before merging a `Dockerfile.local` command change, run it in a rebuilt
  environment and compare `kubectl top pods --containers` with the limit
  in `k8s/overlays/dev-env/resources.yaml`: each `tsc --watch` holds
  350–450 MiB, and `npx` adds a ~115 MiB `npm exec` parent. Find OOM
  kills via describe's `Last State`; split usage by process with VmRSS.

## Testing the router locally

Check its config with `envoy --mode validate` in the Envoy image. A
running Envoy accepts connections only after fetching the JWKS, so use
the real dev Cognito issuer and wait a few seconds before requests; 503
on a routed path means the JWT check passed and no upstream runs.
