# Customer.io API notes

Read these before planning any Customer.io change. The skill itself only
reads; every external change needs Bob's approval for the environment,
target, exact change and recipients. Ask again if the scope changes;
tooling approval does not authorize live changes.

- All workspaces are shared. Preserve shared templates and use a separate
  template for a use that needs independent ownership.
- Never send to a customer or production recipient as a tooling check.
  Inspect before a change and verify afterward. After an error, inspect
  live state before considering a retry; never retry mutations
  automatically.
- The transactional SMS API takes a template ID or trigger name, not a
  body. The transactional API does not create templates. Its content
  update endpoint covers email, excluding Design Studio content.
- Use the Customer.io UI for SMS template edits and creation. Read the
  Chrome skill before browser work and apply the same approval rules. Do
  not use undocumented endpoints or retrieve credentials from browser
  storage.
- API reference:
  https://docs.customer.io/integrations/api/app/tag/transactional/
