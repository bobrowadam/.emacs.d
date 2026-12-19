# Reading hard-to-query logs

- Long structured log fields, such as the JSON-encoded attributes.error
  that Effect services (golem) log, are missing from ES|QL, even with
  `KEEP attributes.*`, because they are not indexed as keywords. Find the
  record in ES|QL, then read it with DOCUMENTS filtered on a keyword field
  ES|QL returned, such as attributes.fiberId. A DOCUMENTS term filter on
  body.text matches a short event name exactly, such as
  file_processing_stage_failed; use match_phrase for longer messages.
- TypeORM QueryFailedError logs keep the SQL and its bound values in
  attributes.err.query and attributes.err.parameters, and the conflicting
  key in attributes.err.driverError.detail: read them with DOCUMENTS to
  get IDs (Stripe customer, user) the message omits.
- NestJS HTTP access logs (body.text "request completed") keep the
  request in attributes.req.method, attributes.req.url and
  attributes.res.statusCode. ES|QL rejects them as unknown columns, and a
  DOCUMENTS wildcard or prefix filter on them fails its shards, because
  attributes is a keyed flattened field. Read them with DOCUMENTS: filter
  match_phrase body.text "request completed" plus a terms filter listing
  the exact URLs, such as a resource's base path and each /begin, /close
  sub-route, over a narrow window.
- A body.text LIKE with a leading wildcard across all services over a
  week or more scans every document and can exceed five minutes; filter
  service.name first and match body.text with == where the event name is
  known. Equality on a keyword field, such as attributes.file_id, stays
  fast over 60 days; use it to read an item's earlier history.
- Pod restarts: a restarted container logs startup again under the same
  pod name, so count `*Started server process*` per k8s.pod.name and look
  for more than one per container (Python services log it twice at
  startup, so compare against the usual count). kubectl shows only
  current pods and about an hour of events.
