# Read when checking dev EKS health or preview capacity

## Layout
- Develop is the bradwell namespace on main-node-group. Previews are
  preview-* namespaces; dev-mode ones (bradwell.ai/dev-env=true) run on
  the tainted preview-node-group.

## Health check
- Check nodes -L eks.amazonaws.com/nodegroup, top nodes, pods -A not
  Running or Completed, bradwell deployments short of ready, and Warning
  events. Minutes-old pods failing readiness are a rollout.
- For Pending preview pods, describe one. "Insufficient cpu" means the
  pool is short: compare eks describe-nodegroup scalingConfig with the
  ASG's autoscaling describe-scheduled-actions before touching manifests.
- For a Node Not Ready alert, check whether the node still exists; if
  not, read autoscaling describe-scaling-activities for each
  eks-* ASG and the node's last data in ES (MIN and MAX @timestamp WHERE
  k8s.node.name == NODE, BY data_stream.dataset). A preview-pool
  scale-in that matches its last data means the node was NotReady while
  it shut down, as expected. Gone instances soon vanish from ec2
  describe-instances.
- Off hours the preview pool is one full node, so a rollout restart stays
  Pending; patch the pod in place or rollout undo. Kill test processes in a
  pod by PID: pkill -f matches its own sh -c, -o the app's older watcher.
- If every *.dev.gist.legal host times out, local Twingate is down;
  curl --resolve HOST:443:ALB_IP returning 403 shows the ALB is up.

## Sizing
- Size by CPU requests as well as memory: sum one environment's
  container requests and subtract an empty node's DaemonSet requests
  from its allocatable, because requests decide scheduling.
- Scheduled ASG actions own the preview pool's size (Terraform ignores
  desired_size). They run Sunday to Thursday only, and a missed one never
  fires late. To scale outside them, use autoscaling
  set-desired-capacity or eks update-nodegroup-config; the next action
  resets it, so a Friday scale-up lasts until Sunday night. Set it back
  after a test.
