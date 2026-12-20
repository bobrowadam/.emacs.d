# Disk, shards, ILM and what fills the cluster

Read cluster APIs with `(elasticsearch::elasticsearch :get PATH)`; pass a
POST body as `:json (mentat-http:obj ...)`, since `:body` fails.

1. `/_cat/allocation?format=json` and `/_cluster/health`. Above the 90%
   high watermark, new rollover write indices stay unassigned, so their
   data stream goes red and its ingestion stops while others continue.
2. Unassigned rows of `/_cat/shards`, then
   `POST /_cluster/allocation/explain` for the reason and start time.
3. `/_data_stream/*/_stats`: size and `maximum_timestamp`, which dates
   when ingestion stopped; `/_data_stream/*` gives policy and write index.
4. `/_ilm/policy/NAME` and `/INDEX/_ilm/explain`. Delete `min_age` counts
   from rollover. Predict each stream's next rollover: it fails the same way.
5. `/_cat/indices` weekly backing-index sizes give the trend.
   Snapshots live in `found-snapshots`, not node disk.

Attribute spans by environment, `service.name`, `scope.name` and `name`.
For trace roots, over one hour run `STATS n = COUNT(*), root =
MAX(root_name) BY trace_id`, with `root_name` set only when
`parent_span_id` is empty, then group by root.

Deleting indices or changing replicas, ILM or sizing needs Bob's approval:
report options with trade-offs and stop.
