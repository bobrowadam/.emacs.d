# Dev-mode environments on dev EKS

`task preview:dev NAME=x` runs a branch on dev EKS with Skaffold sync.

Before starting, reaching or removing one, read
(doc 'bradwell-dev "dev-mode-lifecycle").

## Check shared capacity before adding an environment

- **Node memory.** Preview pods run only on `workload=preview` nodes, with
  no autoscaler, so pods stay Pending when requests are full. Check
  `kubectl describe nodes -l workload=preview | grep -E '^Name:|memory +[0-9]'`.
- **ALB.** Previews join the ALB group `preview-group`; older ones may
  still sit in `main-group` with shared dev. Each ALB allows 100 rules
  (L-7EED9B64, adjustable, no published maximum) and 100 target groups
  (not adjustable); count with `aws elbv2 describe-rules` and
  `describe-target-groups`. Going over fails
  every ingress in the group with FailedDeployModel "too many attached".
  Per-path ingresses cost 17 rules and 10 target groups an environment;
  the per-environment Envoy router in `k8s/overlays/dev-env/router.yaml`
  cuts that to one of each.
- **Disk.** Read `kubectl get --raw /api/v1/nodes/NODE/proxy/stats/summary`
  (`.node.fs`, `.node.runtime.imageFs`).

Size nodes from `kubectl top pods -n NAMESPACE`, not requests.

## Testing the router locally

Check its config with `envoy --mode validate` in the Envoy image. A
running Envoy accepts connections only after fetching the JWKS, so use
the real dev Cognito issuer and wait a few seconds before requests; 503
on a routed path means the JWT check passed and no upstream runs.
