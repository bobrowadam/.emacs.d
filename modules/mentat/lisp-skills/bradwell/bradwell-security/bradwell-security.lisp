(defpackage #:bradwell-security
  (:use #:cl)
  (:documentation
   "Investigate a Bradwell security finding, such as an internal penetration
test report, and propose a fix plan Bob can act on. Instruction-only; use
the linear, postgres, bradwell-aws and gist-browser skills for the reads.

Procedure:
1. Read the finding and its acceptance criteria on the Linear issue. Trace
   the endpoint the tester hit down to the shared function it reaches,
   then list every other entry point that reaches the same function or
   bypasses it, because a finding on one endpoint usually applies to all.
2. Inventory existing controls before proposing new ones: in code, in
   Terraform under infrastructure/, and live in AWS (read-only, with the
   bradwell-aws skill). Lead the report with controls and infrastructure
   that already exist and can be extended, because Bob asks about them
   before reading the options. Investigate on a checkout fast-forwarded
   to origin/main, and recheck each gap there before drafting fix issues,
   because a stale checkout reports controls that already landed.
   For each attack path, confirm it is reachable: the auth model (bearer
   tokens only means a browser cannot navigate to an API file URL) and
   whether the risky code has any callers, because an unreachable path
   turns a planned fix into dead-code removal.
3. Size any new rule on prod with one aggregate read-only query (postgres
   skill), such as extension by mime_type counts before an allowlist.
   Never read file names, contents or other customer data.
4. Check live response headers with curl -sI against an API path without
   credentials; the 401 still carries the CloudFront and helmet headers.
5. Report current state, options with tradeoffs, a recommended plan in
   steps, and open questions. Stay read-only unless Bob authorizes changes.

Design rules Bob holds:
- Put a security control at the one boundary every caller passes through,
  so feature code knows nothing about it: callers neither pass allowlists
  nor call validators. Keep a feature's product limits (which types it
  accepts) separate from the security rule. When no single boundary
  exists, propose creating one, such as one store that owns every
  user-visible write, type checks and scan status, instead of a check per
  caller.
- Say which control meets which acceptance criterion. A signature malware
  scanner such as GuardDuty misses benign active content (PDF JavaScript)
  and exploits aimed at our own parsers, so it cannot close those alone.
- Never call a server-side step safe because it runs on the server.
  Native-code parsers that read untrusted bytes can run an exploit with
  their pod's credentials; name each parser, where it runs and what that
  pod can reach.
- Libraries must be MIT, Apache or BSD licensed. pikepdf (MPL) and PyMuPDF
  (AGPL) are out; ClamAV (GPL) needs team sign-off.

references/untrusted-files.md maps where uploaded bytes enter, get parsed,
are stored, scanned and served. Verify it against current code before
relying on a detail."))
