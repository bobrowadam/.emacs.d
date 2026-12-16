# Reading a PR's prod Terraform plan

Every PR that touches `infrastructure/` runs `infra-check (prod) / infra-check`, a real
`terraform plan` against prod state. Its job log answers most apply-order and secret
questions without AWS credentials, which local SSO sessions often lack.

    gh pr checks PR --repo bradwell-ai/bradwell-monorepo        # find the infra-check (prod) job URL
    gh api --allow-escape-sequences repos/bradwell-ai/bradwell-monorepo/actions/jobs/JOB_ID/logs \
      | sed -E 's/\x1b\[[0-9;]*m//g' > /tmp/plan.log

Read the job's log through the jobs API: `gh run view --log` refuses while other jobs in the
run still run, and plain `gh api` refuses Terraform's colored output.

Then grep the log rather than printing it whole:

- `Read complete ... [id=/bradwell/prod/...]` on a `data.aws_ssm_parameter` proves the
  parameter already exists in prod. A missing parameter fails the plan, and then the merge's
  prod apply fails too.
- New sensitive values should show as `(sensitive value)`. Grep the log for the secret's
  shape (for example `hooks.slack.com`) and expect no matches; report only the count.
- `Plan: N to add, M to change, K to destroy` and the `will be` lines cover everything
  pending in prod, not just this PR. Separate the PR's own resources from drift already on
  main. The merge applies all of it.

Prod apply order, from `deploy-services-prod.yml`: the `deploy-lambda` job uploads the
Cognito trigger Lambda zips to S3 first. `infra-check` then applies the saved plan, which
points the functions at the new zip version and sets their environment together, because
the functions pin `s3_object_version`. So code and its new environment variables go live in
the same apply.

SSM values that Terraform reads into Lambda environment variables are stored in plaintext in
Terraform state and in the function configuration. The Lambda's role needs no SSM permission
for them.
