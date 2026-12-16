# Diagnose a missing Pi update notice without restarting

Compare the Emacs-selected Pi's `--version` with `version` from `curl -fsS --max-time 8 https://pi.dev/api/latest-version`. The running binary may be older than the one on disk.

For a newer release:

1. Inspect `mentat--buffer-muted-pi-update-versions` with `boundp` in live Emacs. Muting lasts across conversations until restart. Display alone doesn't mute. Check the loaded checkout for older behavior.
2. Search `mentat-buffer-mode` buffers for `Pi VERSION available` without changing point, narrowing or selection. Report matches and visibility via `(get-buffer-window b t)`. Old cards don't prove an update is due.
3. Trace session startup in `pi-extensions/src/mentat-pi-update.ts` through rendering in `mentat-buffer.el`. Don't restart sessions or clear mute state.

For extensions search for `Package updates are available`. Pi checks the profile's configured packages, not every explicit launch-time extension.
