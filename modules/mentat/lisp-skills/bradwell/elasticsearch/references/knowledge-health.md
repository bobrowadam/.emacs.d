# Knowledge event-loop health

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
