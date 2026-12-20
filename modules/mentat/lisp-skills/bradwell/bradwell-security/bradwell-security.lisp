(defpackage #:bradwell-security
  (:use #:cl)
  (:documentation
   "Triage Bradwell security findings. Stay read-only until Bob authorizes changes.

1. Read the Linear finding and acceptance criteria. On current origin/main,
   trace the reported route to the shared operation. Check alternate callers,
   actual use and auth: dead code is not a reachable vulnerability.
2. Inventory controls in code, Terraform and live AWS (bradwell-aws). For
   headers, compare an unauthenticated curl -sI with the response path in
   code. Recheck gaps on main before drafting issues.
3. Size the impact with an aggregate production query (postgres); never
   read filenames or customer content. Trace affected consumers. Propose
   measuring false positives and added user wait before enforcing new rules.
4. Lead with reusable controls. Map gaps and remedies to acceptance criteria,
   then give tradeoffs, a staged recommendation and open decisions. Put
   enforcement at a shared boundary, not in each caller. Keep feature limits
   separate from security policy.

For files read (doc 'bradwell-security \"untrusted-files\"); for quoted
third-party text read (doc 'bradwell-security
\"untrusted-text\"); for links or images in replies read
(doc 'bradwell-security \"reply-exfil\"); for scan rollout
also read (doc 'bradwell-security \"scan-ux\")."))
