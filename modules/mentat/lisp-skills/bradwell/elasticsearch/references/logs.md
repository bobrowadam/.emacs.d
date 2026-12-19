# Log conventions in logs-generic.otel-default

Live state overrides these notes; tell Bob when they are wrong.

- Severity numbers are 21 fatal, 17 error, 13 warning, 9 info, 5 debug.
  severity_text mixes cases (ERROR, Error).
- `(es:severity)` returns an ES|QL expression for the number, from
  severity_number or else severity_text, as in
  `(format nil "FROM ~A | EVAL sev = ~A | WHERE sev >= 17" index (es:severity))`.
- Error documents are OpenTelemetry span exception events from the NestJS,
  HTTP, psycopg2 and gRPC instrumentation, not logs: records with
  attributes.error.id, grouping_key, grouping_name and exception.handled,
  but no severity or body.text. Most are expected, such as
  ConflictException, BadRequestException, NotFoundException, ECONNRESET,
  ERR_CANCELED and VaultOperationAccepted (a 202), so they are not errors.
  TRIAGE counts them in its own error_docs column, apart from errors and
  warnings; group them by attributes.error.grouping_name to see which.
- About 85% of records have no severity at all: all langfuse logs,
  kube-system (aws-ebs-csi-driver, kube-proxy, external-dns), client, and
  most files-processing-worker logs. Bradwell services mostly have one;
  their unlabeled lines are stdout with the level in body.text.
- Dev and prod share the cluster: filter service.environment ("dev" or
  "prod") unless the task covers both. Preview namespaces report "dev".
- Services are in service.name; the namespace is
  resource.attributes.k8s.namespace.name. Pods are k8s.pod.name and
  deployments k8s.deployment.name; these ES|QL aliases also work in
  DOCUMENTS filters.

Also (doc 'elasticsearch NAME) for:
- "log-reading": fields ES|QL misses, access logs, slow scans, restarts
- "request-failures": placing a failure a client reported
- "knowledge-health": Knowledge event-loop lag and ingest
- "agent-context", "agent-turns": webapp agent context size; turn usage and latency
- "agent-compaction": large contexts after compaction
