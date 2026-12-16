# Timing queries on prod without reading customer data

Use this to measure how long a service query takes on real data, such as
an index scan against its fallback, while returning only counts.

## Recipe

- Wrap the service's query so it returns `count(*)`, never content. Keep
  its ORDER BY, LIMIT and filters, or the planner picks another plan.
- SELECT allows one statement, so `SET LOCAL` is unavailable. Set session
  parameters in a materialized CTE that the main query joins:
  `WITH s AS MATERIALIZED (SELECT set_config('hnsw.ef_search', '101', true) a, ...)`
  then `FROM s, ...`.
- For vector searches, take the query vector from a stored row
  (`SELECT embedding FROM table OFFSET 500 LIMIT 1` in a materialized CTE)
  and feed it through `LATERAL`. No embedding call or customer text is
  needed.
- Pick test tables from catalog sizes:
  `pg_class.reltuples` joined to `pg_namespace`, largest first.
- Run all timings inside one `postgres:with-tunnel`, and first time
  `SELECT 1`: each select's `timings.query` includes about 2 s of
  connection overhead to subtract.
- Run each query twice. The first run shows cold-cache cost and the
  second shows warm-cache cost; report both.
- Give slow candidates `:statement-timeout-ms` and wrap them in
  `handler-case`, so one timeout records as "over the limit" instead of
  aborting the batch.
</content>
</invoke>
<invoke name="mcp__custom-tools__edit">
<parameter name="path">/Users/bob/.emacs.d/modules/mentat/lisp-skills/bradwell/postgres/postgres.lisp