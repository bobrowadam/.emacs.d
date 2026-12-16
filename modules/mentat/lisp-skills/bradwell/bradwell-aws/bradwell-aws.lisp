(defpackage #:bradwell-aws
  (:use #:cl)
  (:documentation
   "Read and change the AWS configuration of Bradwell's deployed services:
service settings in SSM Parameter Store, GuardDuty malware scanning and the
WhatsApp Business account in AWS End User Messaging Social. Run the aws CLI
with run-command. Pass environment overrides only to the child process.

Accounts and login:
- Use the CLI profiles bradwell-dev (account 334602726925, us-east-1) and
  bradwell-prod. Names such as bradwell-dev-new are account names, not
  profiles; check ~/.aws/config before trying one.
- When a call fails with an expired SSO token, ask Bob to run
  aws sso login --profile NAME, because it opens a browser. Then retry.

Service configuration:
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

Bedrock models:
- Before trusting a new or changed model ID, such as in a fallback chain,
  allowlist or overlay env, check both accounts serve it: aws bedrock
  list-foundation-models --by-provider openai (or anthropic) and
  list-inference-profiles, in us-east-1 for each profile. Code calls the
  us. geo profile, so both the base ID and us.ID must appear.
- Check pricing against the AWS model card,
  docs.aws.amazon.com/bedrock/latest/userguide/model-card-PROVIDER-ID.html
  (dots in the ID become hyphens); strip tags with python3 -I and read the
  text around input tokens for the Geo CRIS short- and long-context rates.
- To find a model ID set outside the repository, scan the SSM
  parameters under /bradwell/ with get-parameters-by-path --recursive
  --with-decryption piped to python3 -I that prints only parameter names
  and keys whose value contains the ID, never other values.

Monitoring and alarms:
- To inventory outage alerting outside PostHog, combine es:find-rules
  (Kibana rules) with aws cloudwatch describe-alarms, route53
  list-health-checks and synthetics describe-canaries. Prod alarms notify
  the SNS topic bradwell-prod-alerts; sns list-subscriptions shows where it
  delivers.
- Check each alarm's dimensions against the live resource, such as
  cloudfront list-distributions for a DistributionId, because Terraform
  can wire an alarm to a retired resource and the alarm then stays OK.
  A StateReason saying no datapoints were received marks such a dead
  alarm; confirm with get-metric-statistics on the alarm's exact
  dimensions. CloudFront metrics exist only with Region = Global beside
  DistributionId, so an alarm without it never gets data.
- Prod alarms reach Slack through AWS Chatbot (its API answers in
  --region us-east-2) in #aws-production-alerts, not #production-alerts,
  where Kibana and PostHog post. #production-alerts is private: before
  pointing the Chatbot configuration at it, ask Bob to /invite the Amazon
  Q Developer app there, because Chatbot cannot post to a private channel
  it is not in; slack::api conversations.members shows its bot members.
  The Better Stack status page watches only
  the marketing site. An outside uptime probe can check the SPA but not
  /api, since the ALB validates a JWT on every API route.
  The alarms are defined in infrastructure/modules/monitoring/main.tf and
  wired per environment in infrastructure/environments/ENV/main.tf.
- A green OK post for an alarm unknown to you is usually a new alarm's
  first evaluation, because its OK action fires on INSUFFICIENT_DATA to
  OK. Confirm with describe-alarm-history --history-item-type StateUpdate
  (no earlier ALARM) and git log -S ALARM_NAME origin/main for the commit
  that added it. Keep OK actions: they post recoveries after real outages.
- To triage an alarm's Slack post, read cloudwatch describe-alarm-history
  --history-item-type StateUpdate first: alarms have OK actions, so a
  newly created alarm posts a green OK on its first INSUFFICIENT_DATA to
  OK transition, which needs no action. git log origin/main -S ALARM-NAME
  finds the change that created it. For a Route 53 health-check alarm,
  route53 get-health-check-last-failure-reason shows each region's
  checker result.

Dev EKS cluster health:
- Use kubectl --context arn:aws:eks:us-east-1:334602726925:cluster/
  bradwell-dev-eks, not a short alias that may point elsewhere. The shared
  develop environment is the bradwell namespace on the main-node-group;
  previews are preview-* namespaces, dev-mode ones on the tainted
  preview-node-group. A broken develop also blocks production builds.
- Check: kubectl get nodes -L eks.amazonaws.com/nodegroup, top nodes,
  pods -A not Running or Completed, bradwell deployments whose ready
  count differs, and Warning events. Readiness failures on pods only
  minutes old are a rollout starting up, not a fault.
- Check the shared ALB too: every ingress with annotation
  alb.ingress.kubernetes.io/group.name main-group, develop's and every
  preview's, lands on one ALB whose listener allows 100 rules (quota
  L-7EED9B64). Count with elbv2 describe-rules per listener, and per
  namespace by summing spec.rules[].http.paths in kubectl get ingress -A
  -o json. Develop takes about 28 and each preview about 17, so a few
  concurrent previews fill it. Past the limit the controller applies no
  change to any ingress in the group, develop's included. To isolate
  develop, previews can use their own group (preview-group) instead.
- An ALB in any group must carry the wafv2-acl-arn annotation with the
  dev public-alb-access Web ACL (Terraform output alb_web_acl_arn),
  because that ACL, not the security group, keeps previews behind
  Twingate. Verify with aws wafv2 get-web-acl-for-resource
  --resource-arn ALB-ARN (it takes no --scope).
- Try a group move on one preview before a PR: kubectl annotate its four
  ingresses --overwrite with the new group.name (plus the Web ACL on
  main-ingress). A new ALB reconciles in about 2 minutes and external-dns
  repoints the host's Route 53 record, so no script handles DNS. Check /
  returns 200 over Twingate, /internal 404, /api 401 without a token, and
  curl --resolve HOST:443:ALB-IP from outside Twingate 403. Once previews
  have their own ALB, a CI preview slug (the branch name) equal to a
  develop external-dns host such as alb or dex gives external-dns two
  targets for develop's record, so preview-deploy.yml must reject those
  slugs.
- Raise the quota with aws service-quotas
  request-service-quota-increase; it is free, but a large jump opens an
  AWS support case (status CASE_OPENED) that takes hours to days. Size
  the value for the planned number of concurrent previews, and watch
  get-requested-service-quota-change --request-id ID in a kernel job.
  The quota is per ALB but set account-wide, so it also lifts a separate
  preview ALB.
- Size preview nodes by CPU requests as well as memory: sum one running
  environment's container requests (kubectl get pods -o json), and
  subtract the DaemonSet requests on an empty node from its allocatable,
  because requests, not usage, decide scheduling and CPU can cap the
  count before memory does.
- When scheduled ASG actions own a node group's size (Terraform
  ignore_changes on desired_size), applying a new size leaves the
  current count until the next scheduled action fires, so set it once at
  cutover with aws eks update-nodegroup-config --scaling-config.

Malware scanning:
- GuardDuty Malware Protection for S3 scans new objects per bucket and
  writes the verdict to the GuardDutyMalwareScanStatus object tag. Before
  proposing scanning, list which buckets are covered in each profile:
  aws guardduty list-malware-protection-plans, then
  get-malware-protection-plan --malware-protection-plan-id ID --query
  ProtectedResource.S3Bucket, in us-east-1. Terraform defines the plans in
  infrastructure/modules/storage/*-malware-protection.tf.

WhatsApp message templates:
- aws socialmessaging list-linked-whatsapp-business-accounts gives the
  WABA's AWS id (waba-...), which the other calls take as --id, and its
  Meta wabaId.
- list-whatsapp-message-templates --id ID shows each template's name,
  status, language, category and metaTemplateId.
  get-whatsapp-message-template --id ID --meta-template-id MID returns the
  approved components, to compare against what the code sends.
- The AWS list shows submitted templates with status PENDING; one that
  is missing was never submitted through AWS, so check WhatsApp Manager
  before calling it absent.
- Meta approves templates per WABA, and a send matches the template by
  name and language in the sending number's WABA only, so each
  environment needs its own approved copy even when another WABA's
  identical one is APPROVED. To copy one, write the source's name,
  language, category, components and parameter_format from
  get-whatsapp-message-template into a temp file with python3 -I and pass
  it to create-whatsapp-message-template --id TARGET-ID
  --template-definition fileb://PATH; it returns PENDING, and approval
  can take a day or more.
- Submitting templates and sending messages to real numbers need Bob's
  approval."))
