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

Approvals: changing an SSM config key, submitting WhatsApp templates and
messaging real numbers need Bob's approval.

Dev EKS: use kubectl --context arn:aws:eks:us-east-1:334602726925:cluster/
bradwell-dev-eks, not a short alias that may point elsewhere.

Before assessing a Cognito sign-in change, read (doc 'bradwell-aws \"cognito\").
Read the matching reference below before acting."))
