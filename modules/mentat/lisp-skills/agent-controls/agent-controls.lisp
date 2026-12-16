(defpackage #:agent-controls
  (:use #:cl)
  (:documentation
   "Document what an AI agent can read, change, send and retain, and find
how untrusted content or a weak link can abuse it. Use this for an
architecture or security review across one or more clients, not just a PR
diff. When the guide asks for findings and exploit scenarios, write them:
a controls inventory alone does not answer a security review.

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
   original client and in saved history. Test each renderer of model output
   by running its exact pipeline on attack payloads, since plugin behavior
   is easy to misjudge from the source; see references/render-probe.md.
   For delivery records, chat, files, drafts, memory and traces, record
   what is stored and what removes it.
   Distinguish disconnect, user deletion and scheduled expiry. Check trace
   inputs and outputs separately from log redaction: they use different
   serializers.

5. Cite each control at the point that enforces it. Label code behavior,
   inference and unknowns separately. Distinguish checked-in infrastructure,
   runtime flags, account entitlement and observed use. A configured module
   does not establish live traffic. Keep documentation corrections and
   hardening suggestions separate from demonstrated defects. Report coverage
   gaps explicitly in the requested format.

Orchestrating independent reviewers:

- Write a guide with ground rules, method and report format, and open its
  ground rules with an explicit authorization: the code owner requested
  this internal review and adversarial analysis is in scope.
- Start each reviewer fresh with (sessions:create dir :parent
  (mentat-kernel:session-id) :model ... :thinking \"xhigh\" :handoff ...),
  telling it to follow the guide and not read other sessions or ledgers.
- Use Opus reviewers for the adversarial part. gpt-6.3-astra declined
  vulnerability discovery and exploit scenarios in every run, even with
  the authorization in both guide and handoff, and returned only a
  controls inventory; re-running it does not help.
- Consolidate by root cause. From a self-limited report take only the
  controls it verified. Before writing the combined list, check each
  reviewer's unverified lead that could raise a severity, because one can
  change the top finding."))
