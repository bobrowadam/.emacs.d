# Baseline inventory

Record this before changing anything, so the update can be verified and reverted.

- Identify the Mentat checkout supplying live Emacs and each affected child session. Use `symbol-file` and inspect explicit extension source paths. If the repository is not in the current project, check `~/source/mentat`.
- Read the live default and buffer-local values of `mentat-pi-program` and compare saved configuration. Resolve `node`, `pi` and `corepack` in the Emacs process environment. Run the exact selected Pi executable with `--version`. Identify the executables already running, separately. Do not dump process environments. Check fnm installations and the default Node version.
- Identify each process's `PI_CODING_AGENT_DIR` and profile. Inspect Pi settings, model configuration and project overrides. Check auth keys and presence without returning credential values. Resolve symlinks before editing any shared configuration. Preserve permissions and links.
- Inspect `bob-mentat.el`, `init.org`, `mentat-session.el`, `mentat-profile.el`, `mentat-rpc.el` and `mentat-extensions.el` as relevant. Explicit Mentat options can override Pi settings. Distinguish configured packages, selected extensions and sources actually loaded. Confirm resolved paths.
- Record Git status, declared and installed package versions, and active sessions. Inspect selected private extensions for drift. Report required changes outside Mentat before extending the task to those repositories.

## Missing Pi update notice

1. First compare the exact Emacs-selected Pi executable's `--version` with the `version` from `curl --fail --silent --show-error --max-time 8 https://pi.dev/api/latest-version`. This separates release availability from notice delivery. Check the running process separately if it may predate the executable on disk.
2. For a newer release, inspect `mentat--buffer-muted-pi-update-versions` with `emacs-eval`, guarding with `boundp`. The card's **Mute this version** action suppresses further rendering of that release across conversations until Emacs restarts. An unmuted release is not hidden just because another conversation showed it. Check the source in the loaded checkout if it predates this behavior.
3. Search live `mentat-buffer-mode` buffers for `Pi VERSION available` using `buffer-list`, `with-current-buffer`, and `save-excursion` / `save-restriction`. Use `(get-buffer-window b t)` to tell whether a match is displayed; report the matching buffer without selecting it. A historical card does not imply an update is still needed. If still unexplained, trace the session-start notifier in `pi-extensions/src/mentat-pi-update.ts` and the receiving render path in `mentat-buffer.el`. Do not clear mute state or restart sessions just to locate a notice.
4. For extensions, search for `Package updates are available` instead: this is a regular conversation message from Pi's configured-package update check, not the Pi release card or a registry scan for every explicitly pinned extension. Check the affected profile's configured package sources separately from its launch-time extension arguments.
