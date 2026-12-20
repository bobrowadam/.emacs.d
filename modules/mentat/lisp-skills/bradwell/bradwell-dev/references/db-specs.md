# Database-backed Jest specs

Specs such as `services/users/**/*.db.spec.ts` run only when
`INTEGRATIONS_TEST_DATABASE_URL` is set. Otherwise they report "skipped"
and look green, so when you change SQL they cover, run them yourself.

1. Start a throwaway Postgres on a free port. Port 55432, the one CI uses,
   may already be taken by another local Postgres that rejects CI's
   password:
   `docker run -d --rm --name <task>-test-db -p 127.0.0.1:55433:5432 -e POSTGRES_PASSWORD=postgres -e POSTGRES_DB=gist_test pgvector/pgvector:pg16`
2. Poll `pg_isready -h 127.0.0.1 -p 55433 -d gist_test -U postgres`.
3. From the service, run
   `INTEGRATIONS_TEST_DATABASE_URL=postgresql://postgres:postgres@127.0.0.1:55433/gist_test npx jest FILE`.
   The specs accept only host 127.0.0.1 and database `/gist_test`, and
   each run uses its own schema. If every test fails with "Use the
   disposable local gist_test database", the container or URL lacks
   `gist_test`: rerun step 1 with `POSTGRES_DB` rather than debugging.
4. Remove the container with `docker rm -f` in the same command, so a
   failure doesn't leave it running.
