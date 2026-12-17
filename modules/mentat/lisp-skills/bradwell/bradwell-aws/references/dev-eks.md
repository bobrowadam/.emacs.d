# Read when checking dev EKS health or preview capacity

## Layout
- Develop is the bradwell namespace on main-node-group. Previews are
  preview-* namespaces; dev-mode ones (bradwell.ai/dev-env=true) run on
  the tainted preview-node-group.

## Health check
- Check nodes -L eks.amazonaws.com/nodegroup, top nodes, pods -A not
  Running or Completed, bradwell deployments short of ready, and Warning
  events. Readiness failures on minutes-old pods are a rollout starting.
- For Pending preview pods, describe one. "Insufficient cpu" means the
  pool is short: compare eks describe-nodegroup scalingConfig with the
  ASG's autoscaling describe-scheduled-actions before touching manifests.

## Sizing
- Size by CPU requests as well as memory: sum one environment's
  container requests and subtract an empty node's DaemonSet requests
  from its allocatable, because requests decide scheduling.
- Scheduled ASG actions own the preview pool's size (Terraform ignores
  desired_size), and a missed action never fires late. After a deploy
  that lands past the day's scale-up time, or at cutover, set the size
  with aws eks update-nodegroup-config --scaling-config
  minSize=1,maxSize=M,desiredSize=N; the next scheduled action resets it.
