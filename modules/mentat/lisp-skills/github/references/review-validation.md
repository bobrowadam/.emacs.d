# Scope the review and prove regressions at the pinned SHA

Verify revision. Source-only: skip setup, live calls and probes; cite enforcement and
distinguish configured from running. Otherwise use GitHub files/diff, not stale local base.
Check ci-evidence before findings. Read local-tests before testing, overlap before comparing
siblings, rollout for shared defaults and provider changes.

Prove regressions on same cases at base and head. For read-only review use in-memory probes
and git show SHA:PATH, git grep at SHA; anchor lines there. With dirty checkout load Python
dependencies from pinned blobs via .venv/bin/python -BI -, register modules and __package__
before exec. With writes allowed compare scratch tests importing base beside head; remove
scratch files. Vitest needs --silent=false for logs. Report both outcomes.
