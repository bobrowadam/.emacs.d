(defpackage #:typescript-migrations
  (:use #:cl)
  (:documentation
   "Port a TypeScript workspace across dependency majors without changing behavior.

1. Read the workspace scripts, compiler and lint settings. Check replacement
   signatures against the resolved package sources, including its migration
   notes. For Effect, inspect node_modules/effect/AGENTS.md when present.
2. If switching formatters, isolate the mechanical reformat in its own local
   commit when commits are authorized. Keep API edits out of that diff.
3. Run the workspace typecheck and group diagnostics by code and affected
   module. Separate compiler errors from plugin rules (Effect reports rule
   names alongside TS codes). Fix shared service contracts before consumers;
   rerun after each family of edits to see which downstream errors disappear.
4. Test changed boundaries first. When Vitest constructor mocks receive no
   calls, inspect the first stderr exception before changing expectations:
   a mock invoked with new needs a constructible implementation. Use a class
   or regular function instead of an arrow. For Effect tests, check whether
   the fiber reached the operation before asserting calls or advancing time.
5. Verify the full workspace suite, typecheck, lint, format check and diff
   whitespace. For a cold check with an incremental tsc-compatible script,
   use npm run typecheck -- --tsBuildInfoFile $(mktemp -d)/check.tsbuildinfo
   so existing build metadata cannot mask diagnostics. Report live integration
   coverage separately from automated checks.
6. In an npm workspaces monorepo, list package-lock.json entries for the
   migrated packages before and after (jq over .packages keys ending in
   node_modules/PKG): a bump that satisfies another workspace's range
   dedupes and hoists to the root, so that workspace now runs the new
   version and its nested node_modules/PKG links break. Report it in the
   PR, and never claim other workspaces are untouched without this check.
7. Rewrite version-pinned agent guidance in the same PR: service AGENTS.md
   and service-local skills that name the old major or its APIs steer
   later agents back to removed APIs. For Effect, follow the official
   Effect-TS/skills effect-ts setup: in a monorepo, pin effect as an exact
   root devDependency (npm install -D -E effect@VERSION at the root) so
   node_modules/effect/AGENTS.md and src sit at a fixed root path rather
   than wherever hoisting lands, then link every service's AGENTS.md and
   skill to that root copy and check each relative link resolves. Rename
   old API names in kept service conventions; verify the new names and
   subpath exports against the installed package before writing them.
8. Before calling the port behavior-preserving, diff the defaults of every
   replaced entry point, because green typecheck and tests miss changed
   defaults. Effect 4: ConfigProvider.fromEnv reads empty variables as
   absent, so an empty flag silently takes its withDefault and an empty
   required string fails; pass { preserveEmptyStrings: true } from one
   shared helper used by every entry point, and test an explicitly empty
   variable. HttpRouter.serve adds a per-request logger (every health
   probe) and logs the listen address unless disableLogger: true; drop
   HttpServer.withLogAddress wrappers to avoid a duplicate.
9. Rewire tooling outside the workspace when its compiler or linter
   changes: grep Dockerfile*, skaffold, lefthook.yml and root package.json
   scripts for the old binary (plain tsc, biome). Local watch containers
   must run the workspace's watch script so plugin diagnostics apply, and a
   workspace excluded from the root formatter needs its own pre-commit
   command and root lint/format script entries. Lefthook's default glob
   needs at least one directory for **/, so list both dir/*.ts and
   dir/**/*.ts; prove the command runs by staging a misformatted file and
   running npx lefthook run pre-commit (--file and --all-files still skip
   {staged_files} commands), then restore the file."))
