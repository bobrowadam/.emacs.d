(defpackage #:typescript-migrations
  (:use #:cl)
  (:documentation
   "Port a TypeScript workspace across dependency majors without changing behavior.

1. Read workspace scripts, compiler and lint settings; check replacement
   signatures and migration notes in the resolved package sources (for
   Effect, node_modules/effect/AGENTS.md).
2. Commit a formatter switch's mechanical reformat separately, when commits
   are authorized.
3. Typecheck, group diagnostics by code and module, fix shared contracts
   before consumers, and rerun after each family of edits.
4. Test changed boundaries first; see test-failures.
5. Verify suite, typecheck, lint, format check and diff whitespace; report
   live integration coverage separately. Read monorepo-checks for cold
   typechecks, lockfile hoisting and agent guidance, default-changes before
   calling the port behavior-preserving, and tooling-rewire when the
   compiler or linter binary changes."))
