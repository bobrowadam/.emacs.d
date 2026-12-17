# Rewire tooling after a compiler or linter change

- Grep Dockerfile*, skaffold, lefthook.yml and root package.json scripts for
  the old binary (plain tsc, biome).
- Watch containers must run the workspace watch script so plugin
  diagnostics apply.
- A workspace excluded from the root formatter needs its own pre-commit
  command and root lint/format entries.
- Lefthook globs: list both dir/*.ts and dir/**/*.ts. Prove the hook runs by
  staging a misformatted file and running npx lefthook run pre-commit
  (--file and --all-files skip {staged_files} commands), then restore it.
