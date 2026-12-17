# Bedrock TPM quotas and Terraform plans

## Which models prod calls
- Trust live metrics over code, which holds alias tables and picker models
  prod never calls: cloudwatch list-metrics --namespace AWS/Bedrock
  --metric-name EstimatedTPMQuotaUsage (14 days). ModelId is the us.
  profile for cross-region calls. Add models prod config sets but hasn't
  called yet. ContextWindow and ProjectId series are subsets of the
  ModelId-only series; SCHEMA("AWS/Bedrock", ModelId) skips them.

## Applied quotas and thresholds
- service-quotas list-service-quotas --service-code bedrock, filtered on
  "tokens per minute". For us. profiles use "Cross-region model inference
  tokens per minute for MODEL", not [bedrock-mantle endpoint] or Global.
- Find each model's peak with get-metric-data, Stat Sum, Period 60, over 14
  days (follow NextToken). The metric is one datapoint per request, so
  Maximum shows one request and understates load.
- A model already near quota fires once its alarm exists; daily Maximum
  shows whether it still has traffic.
- Pair a per-model alarm list with one Metrics Insights alarm counting
  usage WHERE ModelId != each listed model, built from the same map, so a
  newly called model can't go unmonitored (see (doc 'bradwell-aws
  "monitoring")).

## Local prod plan
- backend.tf has no bucket: read backend.config.bucket from the main
  checkout's environments/prod/.terraform/terraform.tfstate, then init
  -reconfigure -backend-config=bucket=NAME.
- The twingate data sources need TWINGATE_API_TOKEN: authinfo machine
  gist1.twingate.com, login terraform. Set it only in a wrapper script's
  environment around terraform. Apply only a saved -out plan.
- About 8-10 in-place updates (RDS snapshot name, Twingate addresses,
  CloudFront/S3 policies) recur after every apply; they are not yours.
