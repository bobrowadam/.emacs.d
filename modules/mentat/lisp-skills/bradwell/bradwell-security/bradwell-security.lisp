(defpackage #:bradwell-security
  (:use #:cl)
  (:documentation
   "Triage Bradwell security findings. Stay read-only until Bob authorizes changes.

1. Read the Linear finding and acceptance criteria. On current origin/main,
   trace the reported route to the shared operation. Check alternate callers,
   actual use and auth: dead code is not a reachable vulnerability.
2. Inventory controls in code, Terraform and live AWS (bradwell-aws). For
   headers, compare an unauthenticated curl -sI with the response path in
   code. Recheck gaps on main before drafting issues. Label claims
   observed, documented or inferred, by environment.
3. Size impact with an aggregate prod query (postgres), never customer
   content; first check the feature has prod data. Propose measuring false
   positives and user wait before enforcing new rules.
4. Say whether the risk is new or already accepted on other surfaces, and
   what the new one adds. Explain the threat in plain words. Lead with
   reusable controls at a shared boundary; map remedies to acceptance
   criteria, tradeoffs, user impact and open decisions.

Read (doc 'bradwell-security NAME): \"untrusted-files\"
(files), \"untrusted-text\" (quoted third-party text), \"reply-exfil\"
(links or images in replies), \"scan-ux\" (scan rollout) and
\"email-auth\" (inbound email senders)."))
