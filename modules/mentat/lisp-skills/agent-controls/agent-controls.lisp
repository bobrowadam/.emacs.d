(defpackage #:agent-controls
  (:use #:cl)
  (:documentation
   "Document what an AI agent can read, change, send and retain, and how
untrusted content or a weak link can abuse it, for an architecture or
security review across clients. When asked for findings and exploit
scenarios, write them: a controls inventory alone doesn't answer.

1. Read the supplied guide in full and confirm the revision with
   git rev-parse HEAD. Independent reviews use the checkout and supplied
   material, not earlier reviews; read tests as specifications.
2. Trace one ordinary turn per client: who vouches for the sender, how
   account and organization are chosen, when access is checked, which
   identity reaches tools, who gets the reply. Separate linking, ordinary
   turns, scheduled work and delivery retries.
3. Describe effective permissions per operation: catalog versus runtime
   selection versus service authorization, including background jobs.
   Asking permission isn't server-enforced approval. For proposed actions,
   compare preview, stored decision, final content, recipients and outcome.
4. Follow content beyond the reply: rendering (render-probe), saved
   history, delivery records, files, memory and traces, and what removes
   each (disconnect, deletion, expiry; see retention-audit). Trace payloads
   and log redaction use different serializers.
5. Report per review-evidence. Read independent-reviewers before
   orchestrating several reviewers."))
