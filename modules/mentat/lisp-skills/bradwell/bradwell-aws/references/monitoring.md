# Read when auditing or triaging AWS alarms

- Inventory outage alerting outside PostHog with es:find-rules plus aws
  cloudwatch describe-alarms, route53 list-health-checks and synthetics
  describe-canaries. Alarms live in infrastructure/modules/monitoring/
  main.tf, wired per environment in infrastructure/environments/ENV/.
- Check each alarm's dimensions against the live resource, because
  Terraform can wire an alarm to a retired one and it then stays OK. A
  StateReason of no datapoints marks such an alarm; confirm with
  get-metric-statistics on its exact dimensions. CloudFront metrics need
  Region = Global beside DistributionId.
- Prod alarms notify SNS bradwell-prod-alerts, which reaches Slack via
  AWS Chatbot (API in --region us-east-2) in #aws-production-alerts;
  Kibana and PostHog post in the private #production-alerts. Before
  pointing Chatbot there, ask Bob to /invite the Amazon Q Developer app,
  because Chatbot cannot post to a private channel it is not in.
- Metrics Insights alarms take WHERE with = / != joined by AND, and
  evaluate only the last 3 hours. Test the query first with get-metric-data
  --metric-data-queries file://q.json: label values need single quotes,
  which shell quoting strips inline.
- PostHog alarms: names starting posthog- go through EventBridge to
  PostHog error tracking, set no alarm actions, and never reach Slack.
- Better Stack watches only the marketing site. An outside probe can
  check the SPA but not /api, where the ALB validates a JWT.
- To triage an alarm's post, read describe-alarm-history
  --history-item-type StateUpdate first: a new alarm's first move from
  INSUFFICIENT_DATA posts OK, or ALARM if it treats missing data as
  breaching before its producer's first run; both clear unaided;
  git log origin/main -S ALARM-NAME finds its change. Keep OK actions:
  they post recoveries. For Route 53 health checks,
  get-health-check-last-failure-reason shows each region's result.
