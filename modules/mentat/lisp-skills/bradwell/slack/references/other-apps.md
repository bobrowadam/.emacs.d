# Other Slack apps

For inspecting, configuring or smoke-testing a Slack app other than bob,
such as Golem's alert bot.

- Configure the app at https://api.slack.com/apps/APP_ID.  Bob saves its
  token in authinfo under a login of his choosing; never ask him to paste
  one, and never print, log or commit tokens, webhook URLs or signing
  secrets.
- Call the API with that token by binding `slack::*login*`:

      (let ((slack::*login* "golem"))
        (slack::api "auth.test")            ; app, bot and workspace identity
        (slack::channel-id "#new-users-signup"))

- Post a smoke-test message only after Bob approves the exact destination
  and text.  Use `slack:post-message` with `:as-bot t` inside the same
  binding, so it carries the Mentat marking.
- In source, store only secret names or paths; values live in secret
  stores.  Golem's Slack wiring is in `tasks/Taskfile.local.yml`,
  `k8s/overlays/*/external-secret.yaml` and
  `services/golem/src/workflows/alert-enricher/slack.ts`.
