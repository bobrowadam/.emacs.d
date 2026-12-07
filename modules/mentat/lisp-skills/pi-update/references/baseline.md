# Baseline inventory

Record this before changing anything, so the update can be verified and reverted.

- Identify the Mentat checkout supplying live Emacs and each affected child session. Use `symbol-file` and inspect explicit extension source paths. If the repository is not in the current project, check `~/source/mentat`.
- Read the live default and buffer-local values of `mentat-pi-program` and compare saved configuration. Resolve `node`, `pi` and `corepack` in the Emacs process environment. Run the exact selected Pi executable with `--version`. Identify the executables already running, separately. Do not dump process environments. Check fnm installations and the default Node version.
- Identify each process's `PI_CODING_AGENT_DIR` and profile. Inspect Pi settings, model configuration and project overrides. Check auth keys and presence without returning credential values. Resolve symlinks before editing any shared configuration. Preserve permissions and links.
- Inspect `bob-mentat.el`, `init.org`, `mentat-session.el`, `mentat-profile.el`, `mentat-rpc.el` and `mentat-extensions.el` as relevant. Explicit Mentat options can override Pi settings. Distinguish configured packages, selected extensions and sources actually loaded. Confirm resolved paths.
- Record Git status, declared and installed package versions, and active sessions. Inspect selected private extensions for drift. Report required changes outside Mentat before extending the task to those repositories.
