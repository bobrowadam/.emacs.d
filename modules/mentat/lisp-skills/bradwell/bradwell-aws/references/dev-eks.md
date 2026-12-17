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
- For a Node Not Ready alert, first check whether the node still exists.
  If it is gone, read autoscaling describe-scaling-activities for each
  eks-* ASG and the node's last data in ES (MIN and MAX @timestamp WHERE
  k8s.node.name == NODE, BY data_stream.dataset). A preview-pool
  scale-in that matches its last data means the node was NotReady while
  it shut down, which is expected. A terminated instance soon disappears
  from ec2 describe-instances, so you can't look up a gone node there.

- If a preview URL times out, try another *.dev.gist.legal host. If
  all time out, local Twingate is down (it resolves them to 100.x):
  curl --resolve HOST:443:ALB_IP returning 403 shows the ALB is up.

## Sizing
- Size by CPU requests as well as memory: sum one environment's
  container requests and subtract an empty node's DaemonSet requests
  from its allocatable, because requests decide scheduling.
- Scheduled ASG actions own the preview pool's size (Terraform ignores
  desired_size), and a missed action never fires late. After a deploy
  that lands past the day's scale-up time, or at cutover, set the size
  with aws eks update-nodegroup-config --scaling-config
  minSize=1,maxSize=M,desiredSize=N; the next scheduled action resets it.
