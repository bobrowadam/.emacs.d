# Run review tests in a fresh checkout

Read project dev skill first. Bradwell: bradwell-dev:test absolute worktree (not
uiop:getcwd), client service for client Vitest. Serialize first install to avoid competing
npm ci. Match CI from the worktree root: npm run typecheck --workspace=<workspace>.
Bare tsc --noEmit skips agents-service's Effect diagnostics and architecture check.
Rerun the full script after compiler fixes: the first failure skips the second check.
Use a named kernel job; preserve exit status, wait up to 580s. Include catalog invariants for registry additions and grep entire
test tree for old defaults, event spies and exact arguments.

Python probes: worktree root .venv/bin/python from service directory with pytest-environment
from workflow, PYTHONPATH and PYTHONDONTWRITEBYTECODE in child. For skipped DB suites inspect
guard; use only a disposable local DB you started on loopback, matching guard. Run pytest -rs
with URL in child, confirm no skips, stop container. Report CI gap.
