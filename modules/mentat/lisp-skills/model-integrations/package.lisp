(defpackage #:model-integrations
  (:use #:cl)
  (:documentation "Integrate model providers and subscription-backed agents into clients.

1. Read the provider's current official authentication and integration docs.
   Identify whether the user wants metered API access or a subscription; a
   model catalog is not evidence that either the transport or login exists.
   Prefer the documented integration that owns login and refresh over
   copying credentials or porting a private endpoint. An agent subprocess
   owns its tools and approvals; don't present it as a raw model provider
   with the host's tool loop unless that contract is actually implemented.
2. Verify the subprocess's effective profile before asking for another
   login. Test from the caller's environment, not just an interactive shell.
   Verify the account without printing credentials or full account payloads.
   For Claude Code, match the browser sign-in flow: use `claude auth login
   --claudeai` for Continue with Google and select the work Google account.
   Use `claude auth login --sso` only for organization-managed SSO, even
   when Google is the identity provider. Resolve a CLI login failure before
   changing the host client; ask whether the error appeared in the browser
   or terminal, and request error text only, never the login URL or code.
3. Smoke-test a harmless streamed turn through the official transport,
   then through the host's actual request entry point. Use a disposable
   directory, an ephemeral read-only turn, and no approvals for the probe.
   Distinguish a successful transport probe, a host-level test, live
   activation, and setup that survives restart in the handoff.

See references/codex-app-server.md for Codex profiles and a turn probe."))
