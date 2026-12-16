# Record the live setup before updating Pi

For rollback, record Git status, declared and installed versions, active sessions and private extension drift. Report changes needed outside Mentat before expanding scope.

- Locate the checkout serving Emacs and each child via `symbol-file` and extension paths. Check `~/source/mentat` if outside the project.
- Compare default and buffer-local `mentat-pi-program` with saved settings. Resolve `node`, `pi` and `corepack` in Emacs's environment. Check fnm installs and default Node. Record the selected executable's `--version` separately from running binaries.
- Identify each process's `PI_CODING_AGENT_DIR` and profile. Check Pi settings, models, project overrides and auth key presence. Never dump environments or credentials. Resolve symlinks; preserve links and permissions.
- Trace overrides from `init.org` and `bob-mentat.el` through Mentat's session, profile, RPC and extension modules. Compare configured packages, selected extensions and actual loaded paths.
