# Verify inbound email sender authentication

1. Read the gate in code: which SES receipt verdicts it requires
   (`dmarcVerdict`, `dkimVerdict`, `spfVerdict`) and whether approvals
   reuse it plus their own checks (secret In-Reply-To, owner match).
2. Read the SES notification docs for each verdict's meaning before
   claiming what it proves. A DMARC `PASS` means SPF *or* DKIM passed
   aligned, so it cannot show which; `GRAY` means no usable DMARC record,
   which a PASS-only gate rejects.
3. DMARC, DKIM and SPF authenticate a domain, never a mailbox (RFC 7489).
   Mapping an address to a user trusts the sender's provider to stop
   users sending as each other; say so in docs.
4. For forwarding or routing hops (Google Workspace routing), find an
   official statement that the envelope sender is kept or rewritten
   before reasoning about SPF; otherwise mark SPF behavior inferred.
5. Separate dev (often direct to SES) from prod (manual routing steps):
   repo docs describing a manual step don't prove it exists; check the
   enable flag in tfvars and say what is unverified.
6. Weigh impact on legitimate mail: senders without DMARC, SPF-only
   senders, and unaligned vendor or default DKIM domains.
