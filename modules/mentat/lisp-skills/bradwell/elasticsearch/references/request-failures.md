# Placing a reported request failure

- To place a request failure that a client or calling service reported,
  such as a PostHog `axios_request_failed`, find its server span in
  traces-*: `kind == "Server"`, `name` is the route template ("METHOD
  /api/..."), duration is in nanoseconds, with
  attributes.http.response.status_code and
  resource.attributes.k8s.pod.name. Filter by service and a window of a
  minute or two around the event. No span means the request never
  reached a pod, so a lone 502 is the ALB or ingress, not the service. A
  span much longer than the caller's timeout (ECONNABORTED) means the
  caller gave up while the server kept going: look for the server's
  success log before calling it a failure. Trace spans have no user ID
  attribute. When a route can return the same status for several reasons,
  keep `trace.id` with the server status and query `logs-generic.otel-default`
  for those trace IDs in the same service, environment, and time window.
  Use `STATS n = COUNT(*) BY body.text, attributes.error.grouping_name` to
  separate the actual exception reason from generic request-failed logs.
  Count requests from the server spans, not the exception documents, since
  one request can produce several exception records.
