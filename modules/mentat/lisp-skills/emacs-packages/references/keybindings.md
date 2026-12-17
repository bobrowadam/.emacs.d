# Bind keys across modes and check completion

1. Bind the parent map, then probe each mode with (with-temp-buffer (delay-mode-hooks
(funcall mode)) (key-binding key)); children can shadow or omit it. Bind only exceptions, in
with-eval-after-load for deferred maps.
2. Apply changes with keymap-set on the live map; reloading defvar-keymap leaves it
unchanged. If replacing a map, setq its expansion and use-local-map in old buffers. Re-probe.
3. For completion, bind completion-in-region-function to a callback running
completion-all-completions on the region, table, predicate and offset; no popup. Check later
init doesn't replace completion-category-overrides.
