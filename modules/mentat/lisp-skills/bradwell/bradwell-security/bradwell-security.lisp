(defpackage #:bradwell-security
  (:use #:cl)
  (:documentation
   "Triage Bradwell security findings. Stay read-only until Bob authorizes changes.

1. Read Linear acceptance criteria. On origin/main trace actual use and auth
   through the shared operation. Compare callers; dead code isn't reachable.
2. Check code, Terraform and live AWS (bradwell-aws). For headers compare
   unauthenticated curl -sI with the response path. Recheck main before
   filing. Label observed, documented and inferred claims by environment.
3. Check for prod data, then size impact with aggregates only (postgres).
   Propose measuring false positives and user wait before enforcement.
4. Split bundled fixes. Walk Bob through one decision at a time. Explain
   the harm plainly: does this feature introduce or materially amplify it?
   Weigh risk reduction against UX cost. Name the owner: callers enforce
   workflow approvals; shared services enforce common controls. Recommend
   keeping, narrowing, deferring or dropping each fix against the criteria.

Read (doc 'bradwell-security NAME): \"untrusted-files\"
(files), \"untrusted-text\" (quoted third-party text), \"reply-exfil\"
(reply links/images), \"scan-ux\" (rollout), \"email-auth\" (senders)
and \"retention\" (expiry/deletion)."))
