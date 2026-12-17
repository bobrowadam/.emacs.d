# Check typography, theme colors and contrast

- Typography: compare against peer rows and reply text; verify (font-get (font-at POS WINDOW)
:size), inherited weight and foreground. Use a fresh instance for changed defface defaults;
reloads and themes keep old specs.
- Theme cycling needs permission. Save custom-enabled-themes and default height; restore both
in unwind-protect.
- Inspect face, font-lock-face and overlays at real text. Compare face-attribute with and
without inheritance per surface. Check face-remapping-alist in the conversation and its
footer; face-attribute reports frame values.
- Measure footer colors against its own background. Aim for modus-themes-contrast ≥ 5:1 for
secondary text.
- Check (get FACE 'theme-face) and follow thin themes to their palette. Prefer a variant
entry over a global hook.
- Mentat-only contrast starts in bob/mentat-update-contrast in init.org. Preview with
face-remap-add-relative and remove only your cookies. Persist via mode hooks and theme hooks;
external themes via a guarded enable-theme-functions hook.
- Before persistence tests remove preview hooks and restore raw attributes. Cycle target,
control, target, snapshotting with copy-tree. Check facep for optional faces.
- Inspect the captures; resolved faces aren't pixels.
