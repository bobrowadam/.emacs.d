;;;; gist-browser.lisp --- Gist web app UI testing with agent-browser

(defpackage #:gist-browser
  (:use #:cl)
  (:documentation "Log in to and test the Gist web app with agent-browser.

This is Bob's private workflow, not Bradwell team policy. Keep account and
profile details out of shared project instructions and package guides.

Drive the browser with AGENT-BROWSER:RUN; read (doc 'agent-browser) first.
Calls from a worktree share that worktree's browser, so validation keeps one
session throughout. Use the chrome skill only when the task needs Bob's
existing Chrome profile. Do not use AGENT-BROWSER:REACH: it sends pages to
Jev, which Bob keeps out of work.

Log in with a saved auth profile. A request to test Gist locally or on dev
approves logging in with the matching profile:

  (agent-browser:run \"--ignore-https-errors\" \"auth\" \"login\" \"gist-local-agent-browser\")
  (agent-browser:run \"auth\" \"login\" \"gist-dev-agent-browser\")

Local is https://localhost:3000; --ignore-https-errors accepts its
self-signed certificate. Dev is https://dev.gist.legal. Default to local or
dev. Confirm the authenticated app loaded before interaction checks or
screenshots.

To test a branch end to end, run it in its dev-mode environment on dev EKS
(the local-dev skill's task preview:dev), not the old preview PR label or a
locally served client, and log in there with the dev profile and --url
<env-url>/login. When reporting a UI check, name the environment and say
whether the content came from the model or was mocked, and claim only what
you saw: Bob asks, and a mocked check does not prove real output. Checking
request bodies, simulating an older or failing API, and reading service
logs are in references/branch-environments.md. Network request listings
include Authorization headers, so return only the fields you need.

Accounts:
- Regular user: adam+agent-browser@gist.legal, Cognito users group, profiles
  gist-local-agent-browser and gist-dev-agent-browser. Use it for non-admin
  testing; admin accounts do not validate regular-user permissions.
- Admin: adam+agent-browser-admin@gist.legal, admins group in the shared dev
  pool, profiles gist-local-agent-browser-admin (with
  --ignore-https-errors) and gist-dev-agent-browser-admin. Use it for
  Backoffice and other admin-only pages.
- Production admin: the same address in the production pool, users and
  admins groups, profile gist-prod-agent-browser-admin, at
  https://gist.legal. Production login and test-data changes need Bob's
  explicit request and confirmation; leave customer data untouched.

The profiles already hold the passwords; do not recreate them or read the
password for routine login. If a profile needs setting up, pass the
password with :INPUT to auth save NAME --password-stdin, reading it from
~/.authinfo.gpg: machine gist-agent-browser-user,
gist-agent-browser-admin or gist-agent-browser-prod-admin, login the
account's address. Never put it in files, arguments, output or replies.

Cognito group changes take effect at the next login, so log in again after
changing an account's groups.

A dev account whose trial has ended is read-only and can't send chats; use
the admin profile for chat checks then. To switch accounts in one browser,
clear localStorage first: auth login waits for a login form that a signed-in
session never shows.

To render exact assistant text without the model (for example security
payloads the agent refuses to repeat), or to serve a worktree's client
against the dev API, follow references/rendering-tests.md. It also covers
keeping tokens out of arguments and output."))
