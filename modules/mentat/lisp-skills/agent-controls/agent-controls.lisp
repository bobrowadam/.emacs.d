(defpackage #:agent-controls
  (:use #:cl)
  (:documentation
   "Document what an AI agent can read, change, send and retain. Use this for
an architecture review across one or more clients, not just a PR diff.

1. Read the supplied guide in full. Check the requested revision with
   `git rev-parse HEAD`. For an independent review, use the checkout and
   supplied material rather than earlier reviews. Keep a source-only review
   local: read test cases as specifications, not as passing results.

2. Follow one ordinary turn per client. Start with the documented flow and
   use `rg -n SYMBOL PATH` to follow the implementation. Record who vouches
   for the sender, how the account and organization are selected, when access
   is checked, which identity reaches tools, and who receives the reply.
   Trace shared code once, then record each client's differences. Separate
   initial linking, ordinary turns, scheduled work and delivery retries.

3. Describe effective permissions by operation. Compare the client's tool
   catalog with runtime selection and service authorization. A read scope
   describes one credential, not the entire session. Include background jobs
   and automatic replies. Distinguish instructions to ask permission from
   server-enforced approval. For a proposed action, compare the preview,
   stored decision, final content and recipients, and recorded outcome.
   Describe what happens to a replacement proposal or an uncertain delivery.

4. Follow the same content beyond the reply. Check what is rendered in the
   original client and in saved history. For delivery records, chat, files,
   drafts, memory and traces, record what is stored and what removes it.
   Distinguish disconnect, user deletion and scheduled expiry. Check trace
   inputs and outputs separately from log redaction: they use different
   serializers.

5. Cite each control at the point that enforces it. Label code behavior,
   inference and unknowns separately. Distinguish checked-in infrastructure,
   runtime flags, account entitlement and observed use. A configured module
   does not establish live traffic. Keep documentation corrections and
   hardening suggestions separate from demonstrated defects. Report coverage
   gaps explicitly in the requested format."))
