# Profile startup and provider-registration failures

Use this when a new Mentat session in one profile fails before Pi is ready,
for example "Mentat command discovery timed out", "Model not found:
PROVIDER/MODEL", or "Unknown provider".

## Procedure

1. Read live state first with emacs-eval: the tail of `*Messages*`,
   `mentat-skill-discovery-timeout`, and the profile's entry in
   `mentat-pi-profiles` (directory, environment, extensions, default
   provider and model). Order the errors in `*Messages*` against reloads
   before you blame a reload.
2. Get the exact discovery arguments from Emacs without starting anything:
     (append (mentat--session-default-arguments DIR)
             (mentat--session-selected-extension-arguments DIR)
             '("--no-session"))
   DIR is the profile's expanded `:directory`.
3. Treat "timed out" as unproven. The discovery wait loop also stops when
   the Pi process exits, so the message can hide a crash at startup. Check
   whether Pi exited before you raise the timeout.
4. Reproduce in isolation with a Node probe in a private /tmp directory.
   Spawn `pi --mode rpc` with those arguments and PI_CODING_AGENT_DIR set to
   the profile directory, send only `get_state` and `get_commands`, and log
   timings, the exit code and stderr. Give it the profile's tools minus
   `lisp`, because the Lisp kernel extension attaches to the kernel at
   session_start when `lisp` is active. No model request is made.
   Run Node and pi by absolute path from the kernel, because the kernel's
   PATH may lack fnm's Node.
5. Bisect provider registration with
     PI_CODING_AGENT_DIR=DIR pi --no-extensions --extension SOURCE --list-models PROVIDER
   and compare it with the other profile's directory and with no
   `--no-extensions`. A provider that loads from settings `packages` but
   not from `--extension npm:...` points to the temporary-scope install.

## Temporary npm extension installs

- Pi installs `--extension npm:...` sources in temporary scope under
  `DIR/tmp/extensions/npm/<hash>/node_modules/<pkg>`. That copy is separate
  from the user-scope `DIR/npm/node_modules` copy that settings `packages`
  use. Mentat passes every selected extension with `--no-extensions
  --extension`, so sessions use the temporary copy.
- A truncated temporary install never repairs itself. If the package
  directory exists without `package.json`, npm's hidden lockfile still
  reports it as installed and prints "up to date". Pi then finds no
  extension manifest and loads nothing, without any error. Check for
  `package.json` in both profiles' temporary copies.
- Removing the broken package directory makes Pi reinstall it on the next
  start. That deletes a cache, so get Bob's approval and do it while no
  session in that profile is starting. Running sessions keep the code they
  have already loaded.
