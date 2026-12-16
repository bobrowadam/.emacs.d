# Check reload safety and mixed Pi/kernel versions

Confirm strict changed Elisp checks on integration tip: sh scripts/check-changed elisp with
newline-separated MENTAT_CHANGED_FILES; verify files compiled. For live record layouts or
registry/inbox tests run make check-reload RELOAD_BASE=<current main revision>. Preserve
layouts for hot reload. Inspect leftover init-directory writes even after passing ERT;
isolate session index caches via mentat-open-session-index-directory and unwind-protect,
don't weaken cleanup. Rerun same transition.

For Pi/kernel changes independently exercise normal trigger through durable outcome at pinned
tip in isolation. If necessary script only model responses on loopback; separate workflow
proof from model judgment. Kernel activates before Pi: check compatibility with old callers,
agree coordinated rollout before merging if unsafe or restart needed. Never bypass reload
guard. Pi reload requires separate approval.
