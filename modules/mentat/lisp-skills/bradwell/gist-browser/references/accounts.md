# Logging in, test accounts and their secrets

Local is https://localhost:3000; add --ignore-https-errors for its
self-signed certificate. Dev is https://dev.gist.legal, production
https://gist.legal. Default to local or dev. Local and branch previews use
the shared dev pool.

  (agent-browser:run "--ignore-https-errors" "auth" "login" "gist-local-agent-browser")
  (agent-browser:run "auth" "login" "gist-dev-agent-browser")

Accounts:
- Regular user: adam+agent-browser@gist.legal, users group, profiles
  gist-local-agent-browser and gist-dev-agent-browser. Use it for non-admin
  testing; admin accounts do not validate regular-user permissions.
- Admin: adam+agent-browser-admin@gist.legal, admins group, profiles
  gist-local-agent-browser-admin and gist-dev-agent-browser-admin. Use it
  for Backoffice and other admin-only pages.
- Production admin: the same address in the production pool, users and
  admins groups, profile gist-prod-agent-browser-admin.

The profiles hold the passwords; do not recreate them or read the password
for routine login. To set a profile up, pass the password with :INPUT to
auth save NAME --password-stdin, reading ~/.authinfo.gpg machine
gist-agent-browser-user, gist-agent-browser-admin or
gist-agent-browser-prod-admin, login the account's address. Keep every
secret for these accounts there, authenticator (TOTP) secrets included, and
never in files, arguments, output, replies or shared stores such as SSM.
Decrypting can wait on Bob's GPG passphrase prompt, so bound the call.

These accounts are Bob's private setup: keep them out of the repo and
shared tooling.

Cognito group changes take effect at the next login. A dev account whose
trial has ended is read-only and can't send chats; use the admin profile
then. To switch accounts in one browser, clear localStorage first: auth
login waits for a login form that a signed-in session never shows.
