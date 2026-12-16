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
- Webapp agent context size: research-service logs
  `webapp_agent_model_stream_timing` (body.text) once per model call, with
  attributes.input_tokens (cached and uncached together),
  attributes.iteration (1 is the turn's first call), attributes.session_id
  and attributes.model. Bucket input_tokens for how large prod contexts
  get. The logs carry no turn ID, so for growth within a turn KEEP
  @timestamp, session_id, iteration and input_tokens, SORT by session_id
  and @timestamp, and start a new turn wherever iteration does not
  increase; growth is the turn's peak minus its first call. Select
  sessions by a STATS MAX(input_tokens) prefilter first, because the raw
  rows of all sessions exceed the 10,000-row LIMIT. Related events: `webapp_agent_context_budget_reached` (the agent
  stopped calling tools near the input limit; has next_context_tokens and
  max_input_tokens) and `context_management_applied` (Anthropic cleared old
  tool results). `deployment.environment == "prod"` filters these.
- Webapp agent turns and caching: stream_timing also has
  attributes.cache_read_tokens, cache_write_tokens, outcome and
  first_content_ms. `webapp_agent_turn_usage` logs once per turn with
  attributes.input_tokens (uncached only), cache_read_input_tokens,
  cache_creation_input_tokens and output_tokens summed over the turn's
  calls. It also has response_mode (fast, standard, deep; absent before
  modes were logged), session_source (web_app, word_addin, outlook_addin,
  teams, whatsapp, chrome_extension), request_to_first_text_ms,
  request_to_stream_end_ms, iterations, completed_with_text and user_id,
  so it answers per-mode or before/after-deploy speed questions in one
  STATS: EVAL a period from a deploy timestamp, then report turns,
  median first-text and end times, p90 end, share over 60 s and mean
  output_tokens BY period, mode or source. Split by session_source,
  because clients differ several-fold, and say these are latency, not
  quality, figures. chats-service logs `Webapp agent request without a
  response mode; using the default` when an old client omits the mode.
  `webapp_agent_request` starts each turn with raw_message_count,
  the messages sent after any compaction checkpoint, so a drop to 1 marks
  the compacted turn. `tool_call_executed` has attributes.tool_name plus
  tool-specific fields, such as requested, found, message_ids and
  latency_ms for recall_conversation. chats-service's `Conversation
  compacted` has camelCase fields (sessionId, inputTokens,
  compactedInputTokens, compactedMessages, durationMs). Join to
  research-service events by sessionId → session_id and timestamp.
- To investigate a large context after compaction, list `Conversation
  compacted` events in the deploy window, then filter research-service
  stream-timing rows with `attributes.session_id IN (...)` for those chats.
  For each event, compare the previous, first post-event, and next turns'
  iteration-1 rows. Use the model's actual `input_tokens`, not chats-service's
  estimates, and compare like models. On Anthropic calls, subtract
  `cache_read_tokens` and `cache_write_tokens` from that total for the
  uncached portion of the first call; turn usage sums all iterations.
  A large uncached portion already present before compaction points to
  per-turn material such as attachment lists, not restored history. To
  measure growth *within* the compacted turn, include later iterations up
  to the next turn and line up the biggest jumps with intervening
  `tool_call_executed` events. Distinguish a large starting prompt from
  new tool results; list the number of events and distinct chats so one
  repeat compaction doesn't inflate the sample.
- To identify what made the Anthropic turn-start prompt large, count
  attachment and proposal-review rows for the affected chats before
  retrieving any content. Treat counts as clues, not token attribution.
  The newest user message and appended working context sit after the
  cache mark; Langfuse does not record that working context.
  To size it, rebuild that block with the deployed code from the
  session's prod rows (attached files, proposal reviews,
  assistant-created files) and count it with claude_bedrock's
  bedrock_token_count, reading BEDROCK_API_KEY from SSM
  /bradwell/dev/bedrock-api-key into the child's environment only.
  Explain it to Bob as what the text is and why it is billed uncached,
  not as "a block", and label any cause not yet measured as a guess.
- Knowledge event-loop health: knowledge-service logs
  `knowledge_processing_runtime` (body.text) every 30 s per pod with the
  top-level field event_loop_lag_ms and attributes.active_requests, and
  `knowledge_event_loop_stalled` only for lags of 5 s or more, with
  attributes.event_loop_stack (read it with DOCUMENTS, filtering
  body.text by match_phrase). Count lag >= 1000 or 2000 per hour to catch
  stalls below the log threshold. Ingest volume is the hourly count of
  body.text LIKE `knowledge_processing_phase_finished*`. Research's calls
  to Knowledge that fail log `brief_dependency_request_failed` with
  attributes.dependency "knowledge" and error_type; follow
  attributes.file_id to `brief_generated` to see whether a retry
  recovered.
- Pod restarts: a restarted container logs startup again under the same
  pod name, so count `*Started server process*` per k8s.pod.name and look
  for more than one per container (Python services log it twice at
  startup, so compare against the usual count). kubectl shows only
  current pods and about an hour of events.
- A body.text LIKE with a leading wildcard across all services over a
  week or more scans every document and can exceed five minutes; filter
  service.name first and match body.text with == where the event name is
  known.
- Long structured log fields, such as the JSON-encoded attributes.error
  that Effect services (golem) log, are missing from ES|QL, even with
  `KEEP attributes.*`, because they are not indexed as keywords. Find the
  record in ES|QL, then read it with DOCUMENTS filtered on a keyword field
  ES|QL returned, such as attributes.fiberId. A DOCUMENTS term filter on
  body.text matches nothing, because body.text is analyzed text.
- NestJS HTTP access logs (body.text "request completed") keep the
  request in attributes.req.method, attributes.req.url and
  attributes.res.statusCode. ES|QL rejects them as unknown columns, and a
  DOCUMENTS wildcard or prefix filter on them fails its shards, because
  attributes is a keyed flattened field. Read them with DOCUMENTS: filter
  match_phrase body.text "request completed" plus a terms filter listing
  the exact URLs, such as a resource's base path and each /begin, /close
  sub-route, over a narrow window.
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
