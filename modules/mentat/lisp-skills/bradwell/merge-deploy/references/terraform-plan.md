# Reading a PR's prod Terraform plan

A PR touching `infrastructure/` runs `infra-check (prod) / infra-check`, a real
`terraform plan` against prod state, readable without AWS credentials. Fetch its
log through the jobs API, because `gh run view --log` refuses while the run is
still going:

    gh api --allow-escape-sequences repos/bradwell-ai/bradwell-monorepo/actions/jobs/JOB_ID/logs \
      | sed -E 's/\x1b\[[0-9;]*m//g' > /tmp/plan.log

Grep it rather than printing it:

- `Read complete ... [id=/bradwell/prod/...]` on a `data.aws_ssm_parameter` proves
  the parameter exists; a missing one fails the plan and the prod apply.
- Secrets should show as `(sensitive value)`; grep for the secret's shape and
  report only the match count.
- `Plan:` and `will be` lines cover all pending prod changes, including drift on
  main. Separate the PR's own resources; the merge applies everything.

In prod, `deploy-lambda` uploads the Cognito Lambda zips before `infra-check`
applies the plan, so code and its new environment go live together. SSM values
read into Lambda environment are plaintext in state and function config.
