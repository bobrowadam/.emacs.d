# Bedrock TPM quotas and Terraform plans

## Which models prod calls
- Trust live metrics over code: code holds alias tables and picker models
  that prod never calls. Run cloudwatch list-metrics --namespace
  AWS/Bedrock --metric-name EstimatedTPMQuotaUsage (14 days of data); the
  ModelId dimension is the us. profile for cross-region calls. Add models
  that prod config sets but that have no traffic yet.
- Ignore the ContextWindow and ProjectId series: they are subsets of the
  ModelId-only series.

## Applied quotas
- service-quotas list-service-quotas --service-code bedrock, filtered on
  "tokens per minute". For us. profiles the applicable quota is
  "Cross-region model inference tokens per minute for MODEL", not the
  [bedrock-mantle endpoint] input/output quotas or the Global ones.
- Before choosing an alarm threshold, find each model's peak: get-metric-data
  with Stat Sum and Period 60 over 14 days (follow NextToken). A model
  already near its quota fires as soon as the alarm exists.

## Local prod plan
- The S3 backend has no bucket in backend.tf. Read it from the main
  checkout's environments/prod/.terraform/terraform.tfstate
  (backend.config.bucket) and run init -reconfigure
  -backend-config=bucket=NAME.
- Run plan with -lock=false and -out to a temp file. Without Twingate
  credentials the plan errors on the twingate data sources but still
  prints the resource list and the Plan: line. Diff in-place updates
  against main to tell drift from your change.
