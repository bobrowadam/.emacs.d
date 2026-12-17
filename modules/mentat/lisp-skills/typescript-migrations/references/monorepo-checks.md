# Check a monorepo port

- Cold typecheck: npm run typecheck -- --tsBuildInfoFile $(mktemp -d)/check.tsbuildinfo,
  so stale build metadata can't mask diagnostics.
- Lockfile: list package-lock.json .packages keys ending in node_modules/PKG
  before and after. A bump satisfying another workspace's range hoists to
  the root, so that workspace runs the new version and its nested links
  break. Report it; never claim other workspaces are untouched unchecked.
- Agent guidance: in the same PR, rewrite service AGENTS.md and skills that
  name the old major or its APIs. For Effect, pin effect exactly as a root
  devDependency (npm install -D -E effect@VERSION) and link each service's
  guidance to the root node_modules/effect/AGENTS.md; check every link
  resolves and verify new names and subpath exports against the package.
