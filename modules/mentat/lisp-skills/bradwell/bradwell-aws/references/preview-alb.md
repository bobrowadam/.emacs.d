# Read before changing preview ingresses or ALB groups

- Ingresses sharing a group.name share one ALB: 100 rules (quota
  L-7EED9B64) and 100 target groups (fixed). Develop takes 28 rules; a
  preview with a rule per path takes 17 rules and 10 target groups, so
  about 10 fit whatever the quota. Past the rule limit no ingress in the
  group updates, develop's included. Count with elbv2 describe-rules and
  describe-target-groups --load-balancer-arn.
- A large rules quota increase opens a support case of hours to days.
  To scale instead, point each environment's one / rule at an Envoy
  router in its namespace: 1 rule and 1 target group each.
- Every ALB needs the wafv2-acl-arn annotation with the dev Web ACL
  (Terraform output alb_web_acl_arn), which keeps previews behind
  Twingate; check with wafv2 get-web-acl-for-resource.
- Move one preview first: kubectl annotate --overwrite its ingresses'
  group.name and Web ACL. Within about 2 minutes, expect / 200 over
  Twingate, /internal 404, /api 401 without a token, 403 from outside.
- If every *.dev.gist.legal host times out, DNS gives a 100.9x Twingate
  address and curl --resolve HOST:443:ALB_IP returns 403, the ALB is fine:
  Bob's Twingate session expired. Ask him to re-authenticate.
- Skaffold and kubectl apply never delete an ingress dropped from the
  manifests, so delete it in the deploy script.
