;;;; elasticsearch.lisp --- Bradwell Elasticsearch and Kibana for the Mentat Lisp kernel

(defpackage #:elasticsearch
  (:nicknames #:es)
  (:use #:cl)
  (:import-from #:mentat-kernel #:present #:auth-secret)
  (:import-from #:mentat-http #:request #:obj #:jget #:to-json #:parse-json
                #:http-error #:http-error-status #:http-error-body)
  (:export #:query #:fields #:values-of #:indices #:documents
           #:triage #:timeline #:severity
           #:mcp #:mcp-tools #:*last* #:*read-only-tools*
           #:find-rules #:rule #:rule-status #:update-rule #:replace-rule-connector
           #:set-rule-enabled #:run-rule-soon #:snooze-rule #:create-rule
           #:saved-object
           #:result-columns #:result-rows #:column)
  (:documentation "Bradwell's Elasticsearch logs and Kibana, through the direct APIs.

Write ES|QL yourself and run it with QUERY; do not use the MCP
generate_esql tool.  It is slow and mishandles time ranges and field
values.  Check field names with FIELDS and actual values with VALUES-OF
before filtering on them.  Every query needs a time window: SINCE is a
duration such as \"30m\", \"6h\" or \"7d\", or an ISO time; UNTIL defaults to
now.  Pass :since :all only for indices without @timestamp.

  (es:indices \"logs-*\")                          list data streams and indices
  (es:fields \"logs-generic.otel-default\" \"sever\")  fields matching a regex
  (es:values-of \"logs-generic.otel-default\" \"service.name\" :since \"24h\")
  (es:query \"FROM logs-generic.otel-default
             | WHERE severity_number >= 17
             | STATS n = COUNT(*) BY service.name | SORT n DESC\" :since \"24h\")
  (es:documents \"logs-generic.otel-default\" :since \"1h\"
                :where '((\"service.name\" . \"files-service\"))
                :fields '(\"@timestamp\" \"body.text\" \"attributes\"))

For prod triage, summarize warnings and errors, then drill in:

  (es:triage :since \"12h\")                          per service, prod, 13+
  (es:triage :since \"12h\" :service \"files-service\" :by \"k8s.pod.name\")
  (es:triage :since \"12h\" :service \"files-service\" :by \"body.text\")
  (es:timeline :pod \"files-service-8478d6b764-4wbjg\" :since \"3h\" :bucket \"5m\")

TRIAGE and TIMELINE take :env (\"prod\" by default, NIL for both) and
:where, an extra ES|QL condition.  For message categories, a per-minute
histogram and samples in one call, use
(es:mcp \"observability_get_logs\" \"start\" \"now-3h\" \"end\" \"now\" \"index\"
\"logs-generic.otel-default\" \"kqlFilter\" \"k8s.pod.name : \\\"POD\\\"\").

Before filtering logs-generic.otel-default, read its conventions in
(asdf:system-relative-pathname \"elasticsearch\" \"references/logs.md\"):
dev and prod share the cluster, most error documents are expected, and it
records the fields and value ranges of known events.  Treat zero rows from
a filtered query as a wrong filter value, not as no data, until a STATS
BY the filtered field shows the values it actually holds: counters such
as iteration may start at 1.

A QUERY over logs-generic.otel-default spanning weeks takes one to two
minutes, so run such queries inside (start-job NAME (lambda () ...)),
one job for several, rather than in a direct lisp call: two in one call
exceed the call's timeout and are cancelled.  A long scan, such as LIKE
on body.text over hours, saturates the cluster and stalls every Kibana
alert rule run until it ends, so narrow it first by service, severity and
the shortest window that answers the question.

QUERY prints a table and returns a RESULT; read its rows with RESULT-ROWS,
each row a vector (use AREF, not DESTRUCTURING-BIND), and a column's
values with (es:column result \"name\").  Queries over weeks of logs can
outlast an evaluation's timeout, so run them in START-JOB; a job keeps
only printed text, so compute inside the job or save the rows in a
DEFVAR rather than reading the RESULT back with JOB-RESULT.  ES|QL caps results
at 1000 rows unless the query has its own LIMIT.  FIRST and LAST are
reserved words in ES|QL and fail as aliases (STATS first = MIN(@timestamp)
gives \"no viable alternative at input first =\"); use names such as t0
and t1.

DOCUMENTS reads _source fields that ES|QL leaves out, such as flattened
objects like attributes; it needs explicit field names.  Its WHERE is an
alist of (field . value) term filters or a Query DSL object.  It prints the
documents, keeps them in es:*last* and returns their count.  _source keeps
the original OpenTelemetry names, such as
resource.attributes.service.name, where ES|QL also offers aliases such as
service.name.  Check the printed count, timeout and shard-failure notices
before treating document results as complete.

Observability tools (services, traces, log rate analysis, change points,
alerts) are Elastic MCP tools: list them with (es:mcp-tools) and call
(es:mcp \"observability_get_services\" \"start\" \"now-1h\").  The last MCP
result is in es:*last*.  Tools outside es:*read-only-tools*, such as cases,
streams and workflow tools, can change state: call them only with Bob's
approval for the exact call, as (es:mcp TOOL :approved t ...). For an
incident, start with service health, then trace metrics and correlated logs.
Use log rate analysis for volume changes. Before calling an incident's
impact small, count affected requests and total eligible requests over the
same window, environment, and route or caller. Count requests, not log
lines, and distinguish failed attempts, successful retries, and requests
that only overlapped a stall. Break down interactive and background work;
overlap alone does not prove added latency. If telemetry cannot support a
rate or latency estimate, say what is missing. Include markdown_link when
reporting cases. Do not check workflow execution status immediately after
invoking a workflow; wait for Bob to ask.

Kibana alert rules: (es:find-rules \"name\"), (es:rule ID), (es:rule-status ID),
(es:update-rule ID NAME PLACE EXPECTED NEW) for PLACE :query, :params or
:message, (es:replace-rule-connector ID FROM TO),
(es:set-rule-enabled ID NAME ENABLED), (es:run-rule-soon ID NAME),
(es:snooze-rule ID NAME UNTIL), where UNTIL NIL ends snoozing, and
(es:create-rule RULE).  To copy a rule into CREATE-RULE, read it with
(es:rule ID :with-type t).  Read the live rule and get approval for the
exact change before writing.  After a failed or canceled update, inspect
remote state before considering a retry.  Fix helper failures instead of
working around their checks, such as the required time window or the MCP
approval.  Read
(asdf:system-relative-pathname \"elasticsearch\" \"references/alerting.md\")
before changing alerting.  Design an on-call rule to fire only when a
whole component fails, such as every route on a pod, because one slow
route or flow is a bug to triage, not a page.  Bob wants such narrower,
low-urgency signals triaged in PostHog error tracking, not posted to any
Slack channel by Kibana.  A Kibana rule sends them there through the
PostHog Capture connector, so a warn-level log can reach PostHog without
service code: read alerting.md before saying where a signal can alert.
Read dashboards and other saved objects with (es:saved-object \"dashboard\" ID). Parse attributes.panelsJSON to inspect
panel titles, descriptions, positions, and section IDs.

Read only the services, environments and time windows the task needs.
Live state overrides the reference notes; tell Bob when they are wrong."))

(in-package #:elasticsearch)

(defparameter *elasticsearch-url* "https://bradwell-6e35cb.es.us-east-1.aws.found.io")
(defparameter *kibana-url* "https://bradwell-6e35cb.kb.us-east-1.aws.found.io")
(defparameter *mcp-url* (concatenate 'string *kibana-url* "/api/agent_builder/mcp"))

(defparameter *print-rows* 50 "Most rows QUERY prints.")
(defparameter *print-columns* 20 "Most columns QUERY prints.")
(defparameter *print-cell* 160 "Most characters printed per table cell.")
(defparameter *max-print* 8000 "Most characters printed for JSON results.")

(defvar *last* nil "The last result of MCP or DOCUMENTS.")

(defun api-key ()
  (list "ApiKey" (auth-secret :host "mcp.elastic.co" :user "bob")))

(defun clip (text limit)
  (str:shorten limit text :ellipsis "…"))

(defun error-reason (condition)
  "Return the most specific reason in an Elasticsearch or Kibana error."
  (let ((body (ignore-errors (parse-json (http-error-body condition)))))
    (format nil "HTTP ~A: ~A" (http-error-status condition)
            (clip (or (and (hash-table-p body)
                           (or (jget body "error" "root_cause" 0 "reason")
                               (jget body "error" "reason")
                               (jget body "message")))
                      (http-error-body condition))
                  2000))))

(defmacro with-api-errors ((what) &body body)
  `(handler-case (progn ,@body)
     (http-error (condition) (error "~A failed: ~A" ,what (error-reason condition)))))

(defun elasticsearch (method path &rest args)
  (with-api-errors ("Elasticsearch")
    (apply #'request method (concatenate 'string *elasticsearch-url* path)
           :authorization (api-key) :timeout 120 args)))

(defun kibana (method path &rest args)
  (with-api-errors ("Kibana")
    (apply #'request method (concatenate 'string *kibana-url* path)
           :authorization (api-key) :timeout 60
           :headers '(("kbn-xsrf" . "true")) args)))

(defun index-path (index)
  (unless (and (stringp index) (cl-ppcre:scan "^[-A-Za-z0-9_.*,]+$" index))
    (error "INDEX must be an index name or pattern, such as \"logs-*\", not ~S." index))
  index)

;;; Time windows

(defun time-bound (value)
  "Return VALUE as an Elasticsearch date: \"6h\" becomes \"now-6h\"."
  (cond ((cl-ppcre:scan "^\\d+[smhdw]$" value) (concatenate 'string "now-" value))
        ((cl-ppcre:scan "^(now|\\d{4}-\\d\\d-\\d\\d)" value) value)
        (t (error "Use a duration such as \"6h\" or \"7d\", or an ISO time, not ~S." value))))

(defun time-filter (since until)
  "Return a Query DSL range filter on @timestamp, or NIL for :since :all."
  (cond ((eq since :all) nil)
        ((null since)
         (error "Give a time window with :since, such as :since \"6h\".  ~
Use :since :all only for indices without @timestamp."))
        (t (obj "range" (obj "@timestamp" (obj "gte" (time-bound since)
                                                "lte" (if until (time-bound until) "now")))))))

(defun window-label (since until)
  (if (eq since :all)
      "all time"
      (format nil "~A to ~A" (time-bound since) (if until (time-bound until) "now"))))

;;; ES|QL

(defstruct (result (:constructor make-result (columns rows window took)))
  "An ES|QL result: COLUMNS is a list of (NAME . TYPE), ROWS a vector of vectors."
  columns rows window took)

(defun column (result name)
  "Return the values of column NAME in RESULT as a list."
  (let ((index (position name (result-columns result) :key #'car :test #'string=)))
    (unless index (error "No column ~S; columns are ~{~A~^, ~}." name
                         (mapcar #'car (result-columns result))))
    (map 'list (lambda (row) (aref row index)) (result-rows result))))

(defun query (esql &key since until)
  "Run ESQL against Elasticsearch over the window SINCE to UNTIL, print the
result as a table and return it as a RESULT.  SINCE is required: a duration
such as \"6h\", an ISO time, or :ALL for indices without @timestamp.  The
window filters @timestamp outside the query text."
  (let* ((filter (time-filter since until))
         (body (elasticsearch :post "/_query" :query '(("format" . "json"))
                              :json (if filter (obj "query" esql "filter" filter) (obj "query" esql))))
         (result (make-result (map 'list (lambda (c) (cons (jget c "name") (jget c "type")))
                                   (jget body "columns"))
                              (jget body "values")
                              (window-label since until)
                              (jget body "took"))))
    (print-table result *standard-output*)
    result))

(defun cell-text (value)
  (clip (str:collapse-whitespaces
         (cond ((eq value 'null) "—")
               ((eq value t) "true")
               ((null value) "false")
               ((stringp value) value)
               ((or (hash-table-p value) (vectorp value)) (to-json value))
               (t (princ-to-string value))))
        *print-cell*))

(defun print-table (result stream)
  (let* ((columns (result-columns result))
         (rows (result-rows result))
         (printed (subseq rows 0 (min (length rows) *print-rows*)))
         ;; Wide results, such as rows without KEEP, show only the columns
         ;; that have values in the printed rows.
         (indexes (loop for j below (length columns)
                        when (or (<= (length columns) *print-columns*)
                                 (some (lambda (row) (not (eq (aref row j) 'null))) printed))
                          collect j))
         (shown (subseq indexes 0 (min (length indexes) *print-columns*))))
    (format stream "~D row~:P · ~A~@[ · ~Dms~]~%" (length rows) (result-window result) (result-took result))
    (when (> (length columns) (length shown))
      (format stream "~D columns, ~D with values; showing ~D.  Add KEEP to choose columns.~%"
              (length columns) (length indexes) (length shown)))
    (when shown
      (format stream "~{~A~^ | ~}~%" (mapcar (lambda (j) (car (nth j columns))) shown))
      (loop for row across printed
            do (format stream "~{~A~^ | ~}~%"
                       (mapcar (lambda (j) (cell-text (aref row j))) shown)))
      (when (> (length rows) *print-rows*)
        (format stream "… ~D more rows; read them with es:result-rows, or aggregate or LIMIT the query.~%"
                (- (length rows) *print-rows*))))))

;; QUERY prints the table, so a RESULT returned as the value of an evaluation
;; shows only a summary.
(defmethod present ((result result) stream)
  (format stream "#<ES|QL result: ~D row~:P, ~D column~:P>"
          (length (result-rows result)) (length (result-columns result))))

(defun quote-field (field)
  (format nil "`~A`" (cl-ppcre:regex-replace-all "`" field "``")))

(defun values-of (index field &key since until (n 20))
  "Return the N most common values of FIELD in INDEX over the window, with counts."
  (query (format nil "FROM ~A | STATS count = COUNT(*) BY ~A | SORT count DESC | LIMIT ~D"
                 (index-path index) (quote-field field) n)
         :since since :until until))

;;; Triage

(defparameter *logs* "logs-generic.otel-default")

(defun severity ()
  "Return an ES|QL expression for a record's severity number in
logs-generic.otel-default: severity_number, else the number severity_text
names.  Error documents, with attributes.error.id, have neither."
  "COALESCE(TO_INTEGER(severity_number), CASE(TO_UPPER(severity_text) IN (\"FATAL\", \"CRITICAL\"), 21, TO_UPPER(severity_text) == \"ERROR\", 17, TO_UPPER(severity_text) IN (\"WARN\", \"WARNING\"), 13, TO_UPPER(severity_text) == \"INFO\", 9, TO_UPPER(severity_text) == \"DEBUG\", 5, TO_UPPER(severity_text) == \"TRACE\", 1, null))")

(defun esql-string (value)
  (format nil "\"~A\"" (cl-ppcre:regex-replace-all "([\\\\\"])" value "\\\\\\1")))

(defun log-conditions (env service pod where)
  "Return the ES|QL WHERE conditions for ENV, SERVICE, POD and WHERE, joined by AND."
  (format nil "~{~A~^ AND ~}"
          (remove nil (list (and env (format nil "service.environment == ~A" (esql-string env)))
                            (and service (format nil "service.name == ~A" (esql-string service)))
                            (and pod (format nil "k8s.pod.name == ~A" (esql-string pod)))
                            (and where (format nil "(~A)" where))))))

(defun triage (&key (env "prod") since until (min-severity 13) (by "service.name") service where (n 30))
  "Summarize logs at MIN-SEVERITY or above in ENV over the window, grouped by
the field BY, together with error documents, and return the RESULT.  Each
row has the record count, errors (17+), warnings, error documents, distinct
pods, first and last times, distinct messages and the most common message
with its count.  Error documents are span exception events without severity,
mostly expected 4xx and cancellations; they count only in error_docs.  An
error document's message is its attributes.error.grouping_name.
BY body.text groups error documents under null; use
attributes.error.grouping_name for them.  BY may be service.name,
k8s.pod.name, k8s.deployment.name or body.text.  SERVICE limits it to one
service, WHERE adds an ES|QL condition, and ENV NIL covers dev and prod."
  (check-type min-severity integer)
  (check-type n (integer 1 1000))
  (query (format nil "FROM ~A
| WHERE ~A
| EVAL sev = ~A
| WHERE sev >= ~D OR attributes.error.id IS NOT NULL
| EVAL message = COALESCE(body.text, attributes.error.grouping_name, attributes.error.grouping_key)
| STATS n = COUNT(*), errors = COUNT(CASE(sev >= 17, 1, null)), error_docs = COUNT(attributes.error.id), t0 = MIN(@timestamp), t1 = MAX(@timestamp), pods = VALUES(k8s.pod.name) BY grp = ~A, message
| EVAL key = CONCAT(TO_STRING(n + 1000000000), message)
| STATS n = SUM(n), errors = SUM(errors), error_docs = SUM(error_docs), t0 = MIN(t0), t1 = MAX(t1), pods = MV_COUNT(VALUES(pods)), messages = COUNT(*), top = MAX(key) BY grp
| EVAL warnings = n - errors - error_docs, top_n = TO_INTEGER(SUBSTRING(top, 1, 10)) - 1000000000, top_message = SUBSTRING(top, 11)
| KEEP grp, n, errors, warnings, error_docs, pods, t0, t1, messages, top_n, top_message
| RENAME grp AS ~A
| SORT errors DESC, n DESC
| LIMIT ~D"
                 *logs*
                 (let ((conditions (log-conditions env service nil where)))
                   (if (string= conditions "") "true" conditions))
                 (severity) min-severity (quote-field by) (quote-field by) n)
         :since since :until until))

(defun bucket-span (bucket)
  (let ((parts (nth-value 1 (cl-ppcre:scan-to-strings "^(\\d+)([smhd])$" bucket))))
    (unless parts (error "BUCKET must be a duration such as \"5m\" or \"1h\", not ~S." bucket))
    (format nil "~A ~A" (aref parts 0)
            (cdr (assoc (aref parts 1) '(("s" . "seconds") ("m" . "minutes") ("h" . "hours") ("d" . "days"))
                        :test #'string=)))))

(defun timeline (&key service pod (env "prod") since until (bucket "5m") where)
  "Count the logs of SERVICE or POD in ENV per BUCKET, a duration such as
\"5m\", over the window, with warnings, errors and distinct pods, and return
the RESULT.  WHERE adds an ES|QL condition; ENV NIL covers dev and prod."
  (unless (or service pod where) (error "Give :service, :pod or :where."))
  (query (format nil "FROM ~A
| WHERE ~A
| EVAL sev = ~A, bucket = DATE_TRUNC(~A, @timestamp)
| STATS n = COUNT(*), warnings = COUNT(CASE(sev >= 13 AND sev < 17, 1, null)), errors = COUNT(CASE(sev >= 17, 1, null)), pods = COUNT_DISTINCT(k8s.pod.name) BY bucket
| KEEP bucket, n, warnings, errors, pods
| SORT bucket
| LIMIT 1000"
                 *logs* (log-conditions env service pod where) (severity) (bucket-span bucket))
         :since since :until until))

;;; Discovery

(defvar *field-cache* (make-hash-table :test #'equal)
  "Field lists by index pattern, with the time they were read.")

(defun field-list (index)
  (let ((cached (gethash index *field-cache*)))
    (if (and cached (< (- (get-universal-time) (car cached)) 600))
        (cdr cached)
        (let* ((body (elasticsearch :get (format nil "/~A/_field_caps" (index-path index))
                                    :query '(("fields" . "*") ("include_unmapped" . "false"))))
               (fields (loop for name being the hash-keys of (jget body "fields")
                               using (hash-value types)
                             unless (char= (char name 0) #\_)
                               collect (cons name (format nil "~{~A~^|~}"
                                                          (loop for type being the hash-keys of types
                                                                collect type))))))
          (setf fields (sort fields #'string< :key #'car))
          (setf (gethash index *field-cache*) (cons (get-universal-time) fields))
          fields))))

(defun fields (index &optional regex (limit 200))
  "Print up to LIMIT fields of INDEX whose names match REGEX, case-insensitively,
with their types.  Return the number of matches.  Field lists are cached for ten
minutes."
  (let* ((all (field-list index))
         (scanner (and regex (cl-ppcre:create-scanner regex :case-insensitive-mode t)))
         (matches (if scanner (remove-if-not (lambda (f) (cl-ppcre:scan scanner (car f))) all) all)))
    (loop for (name . type) in matches
          for i below limit
          do (format t "~A  ~A~%" name type))
    (when (> (length matches) limit)
      (format t "… ~D matches in all; narrow the regex~%" (length matches)))
    (when (null matches)
      (format t "No field of ~A matches ~S among ~D fields.~%" index regex (length all)))
    (length matches)))

(defun indices (&optional (pattern "*"))
  "Print the data streams and open, visible indices matching PATTERN."
  (let ((body (elasticsearch :get (format nil "/_resolve/index/~A" (index-path pattern)))))
    (flet ((names (key)
             (sort (map 'list (lambda (x) (jget x "name")) (or (jget body key) #())) #'string<)))
      (let ((streams (names "data_streams"))
            (plain (remove-if (lambda (name) (search ".ds-" name)) (names "indices"))))
        (format t "Data streams (~D):~%~{  ~A~%~}" (length streams) streams)
        (format t "Indices (~D):~%~{  ~A~%~}" (length plain) (subseq plain 0 (min 100 (length plain))))
        (values)))))

;;; Documents

(defun where-clauses (where)
  "Return WHERE as a list of Query DSL filters: a Query DSL object, or an alist
of (FIELD . VALUE) term filters, where a list VALUE matches any of its values."
  (cond ((null where) nil)
        ((hash-table-p where) (list where))
        ((and (listp where) (every (lambda (c) (and (consp c) (stringp (car c)))) where))
         (loop for (field . value) in where
               collect (if (listp value)
                           (obj "terms" (obj field (coerce value 'vector)))
                           (obj "term" (obj field value)))))
        (t (error "WHERE must be a Query DSL object or an alist of (field . value), not ~S." where))))

(defun documents (index &key since until where fields (limit 10))
  "Read the _source FIELDS of up to LIMIT documents in INDEX over the window,
newest first.  WHERE is a Query DSL object built with MENTAT-HTTP:OBJ, or an
alist of (FIELD . VALUE) term filters, such as ((\"k8s.pod.name\" . \"files-1\")).
FIELDS is a list of explicit names; an object field includes its children.
@timestamp is shown as ISO time.  Print each document as JSON, keep the list
of sources in *LAST* and return the number of documents."
  (unless (and fields (every (lambda (f) (and (stringp f) (plusp (length f)) (not (find #\* f)))) fields))
    (error "FIELDS must be a list of explicit field names, without wildcards."))
  (unless (<= 1 limit 100) (error "LIMIT must be from 1 through 100."))
  (let* ((filter (time-filter since until))
         (clauses (remove nil (cons filter (where-clauses where))))
         (timestamp (member "@timestamp" fields :test #'string=))
         (body (elasticsearch :post (format nil "/~A/_search" (index-path index))
                              :query '(("filter_path" . "hits.total,hits.hits._source,hits.hits.fields,timed_out,_shards.failed,_shards.failures.reason.reason"))
                              :json (obj "query" (obj "bool" (obj "filter" (coerce clauses 'vector)))
                                         "_source" (coerce (remove "@timestamp" fields :test #'string=) 'vector)
                                         "fields" (if timestamp
                                                      (vector (obj "field" "@timestamp" "format" "strict_date_optional_time"))
                                                      #())
                                         "size" limit
                                         "sort" (if (eq since :all)
                                                    #()
                                                    (vector (obj "@timestamp" (obj "order" "desc" "unmapped_type" "date"))))
                                         "track_total_hits" t
                                         "timeout" "30s")))
         (sources (map 'list (lambda (hit)
                               (let ((source (or (jget hit "_source") (obj))))
                                 (if timestamp
                                     (let ((document (obj "@timestamp" (or (jget hit "fields" "@timestamp" 0) 'null))))
                                       (maphash (lambda (k v) (setf (gethash k document) v)) source)
                                       document)
                                     source)))
                       (or (jget body "hits" "hits") #()))))
    (format t "~D of ~D~A matching · ~A~:[~; · TIMED OUT, results are partial~]~%"
            (length sources) (jget body "hits" "total" "value")
            (if (equal (jget body "hits" "total" "relation") "gte") "+" "")
            (window-label since until)
            (eq (jget body "timed_out") t))
    (let ((failed (jget body "_shards" "failed")))
      (when (and (integerp failed) (plusp failed))
        (format t "~D shard~:P failed, results are partial: ~{~A~^; ~}~%" failed
                (remove-duplicates (map 'list (lambda (f) (jget f "reason" "reason"))
                                        (or (jget body "_shards" "failures") #()))
                                   :test #'equal))))
    (dolist (source sources)
      (write-line (clip (to-json source) 3000)))
    (setf *last* sources)
    (length sources)))

;;; Elastic MCP

(defvar *mcp-id* 0)

(defun mcp-call (method params)
  (let ((body (with-api-errors ("Elastic MCP")
                (request :post *mcp-url* :authorization (api-key) :timeout 150
                         :headers '(("Accept" . "application/json"))
                         :json (obj "jsonrpc" "2.0" "id" (incf *mcp-id*)
                                    "method" method "params" params)))))
    (when (jget body "error")
      (error "Elastic MCP ~A failed: ~A" method (to-json (jget body "error"))))
    (jget body "result")))

(defparameter *read-only-tools*
  '("platform_workflows_validate_workflow" "platform_workflows_get_step_definitions"
    "platform_workflows_get_trigger_definitions" "platform_workflows_get_connectors"
    "platform_workflows_get_examples" "platform_core_get_workflow_execution_status"
    "platform_core_list_workflow_executions" "platform_core_cases"
    "platform_core_cases_find_templates" "platform_core_search" "platform_core_get_document_by_id"
    "platform_core_execute_esql" "platform_core_generate_esql" "platform_core_get_index_mapping"
    "platform_core_list_indices" "platform_core_index_explorer" "platform_core_product_documentation"
    "platform_core_integration_knowledge" "security_security_labs_search"
    "observability_run_log_rate_analysis" "observability_get_anomaly_detection_jobs"
    "observability_get_alerts" "observability_get_log_groups" "observability_get_services"
    "observability_get_hosts" "observability_get_trace_metrics" "observability_get_traces"
    "observability_get_runtime_metrics" "observability_get_log_change_points"
    "observability_get_metric_change_points" "observability_get_trace_change_points"
    "observability_get_index_info" "observability_get_service_topology" "observability_get_logs"
    "observability_get_apm_correlations" "platform_streams_inspect_streams"
    "platform_streams_diagnose_stream" "platform_streams_query_documents"
    "platform_streams_list_ilm_policies")
  "Elastic MCP tools that only read.  MCP calls other tools only with :APPROVED T;
Kibana does not mark its tools read-only.")

(defun mcp-tools (&optional regex)
  "Print the Elastic MCP tools whose names match REGEX, with descriptions.
Tools that need :APPROVED T are marked."
  (loop for tool across (jget (mcp-call "tools/list" (obj)) "tools")
        for name = (jget tool "name")
        when (or (null regex) (cl-ppcre:scan (cl-ppcre:create-scanner regex :case-insensitive-mode t) name))
          do (format t "~A~:[  (writes: needs :approved t)~;~]~%  ~A~%  arguments: ~A~%" name
                     (member name *read-only-tools* :test #'string=)
                     (clip (str:collapse-whitespaces (or (jget tool "description") "")) 400)
                     (clip (to-json (jget tool "inputSchema" "properties")) 600)))
  (values))

(defun mcp (tool &rest arguments)
  "Call Elastic MCP TOOL with ARGUMENTS, alternating string keys and values,
or a single JSON object.  Print the result, shortened, and keep the parsed
result in *LAST*.  A tool not in *READ-ONLY-TOOLS* may change Elastic state:
call it only with Bob's approval for the exact call, passing :APPROVED T right
after TOOL."
  (let ((approved (when (eq (first arguments) :approved)
                    (prog1 (second arguments) (setf arguments (cddr arguments))))))
    (unless (or approved (member tool *read-only-tools* :test #'string=))
      (error "Elastic MCP tool ~A may change state.  Get Bob's approval for this call, ~
then pass :approved t after the tool name." tool)))
  (let* ((args (if (and (= (length arguments) 1) (hash-table-p (first arguments)))
                   (first arguments)
                   (apply #'obj arguments)))
         (result (mcp-call "tools/call" (obj "name" tool "arguments" args)))
         (text (format nil "~{~A~}" (map 'list (lambda (part) (or (jget part "text") ""))
                                         (or (jget result "content") #()))))
         (parsed (or (ignore-errors (parse-json text)) text))
         (data (if (hash-table-p parsed) (or (jget parsed "results") parsed) parsed)))
    (when (eq (jget result "isError") t)
      (error "Elastic MCP tool ~A failed: ~A" tool (clip text 2000)))
    (setf *last* data)
    (let ((printed (if (stringp data) data (to-json data))))
      (write-string (clip printed *max-print*))
      (when (> (length printed) *max-print*)
        (format t "~&… ~D characters in all; read es:*last* with mentat-http:jget~%" (length printed))))
    (values)))

;;; Kibana

(defparameter *read-only-rule-fields*
  '("id" "rule_type_id" "consumer" "enabled" "execution_status" "monitoring"
    "created_by" "created_at" "updated_by" "updated_at" "api_key" "api_key_owner"
    "api_key_created_by_user" "revision" "running" "scheduled_task_id" "last_run"
    "next_run" "snooze_schedule" "mute_all" "muted_instance_ids" "muted_alert_ids"
    "notify_when" "throttle")
  "Alert rule fields Kibana rejects in an update.")

(defun rule-id-path (id)
  (unless (and (stringp id) (cl-ppcre:scan "^[A-Za-z0-9_-]+$" id))
    (error "Rule ID must look like 6f9ee2aa-bb96-47b5-ae2c-cd8f2ba0fa66, not ~S." id))
  (format nil "/api/alerting/rule/~A" id))

(defun put-safe (rule)
  "Remove RULE's read-only fields so it can be sent back in a PUT."
  (dolist (field *read-only-rule-fields*) (remhash field rule))
  (when (eq (jget rule "alert_delay") 'null) (remhash "alert_delay" rule))
  (unless (vectorp (jget rule "tags")) (setf (gethash "tags" rule) #()))
  (loop for action across (or (jget rule "actions") #())
        do (remhash "connector_type_id" action) (remhash "uuid" action))
  rule)

(defun rule-query-place (rule)
  "Return the object and key holding RULE's query text: KQL for searchSource
rules, the Query DSL JSON string for esQuery rules, ES|QL for esqlQuery rules."
  (let ((params (jget rule "params")))
    (cond ((stringp (jget params "searchConfiguration" "query" "query"))
           (values (jget params "searchConfiguration" "query") "query"))
          ((stringp (jget params "esQuery")) (values params "esQuery"))
          ((stringp (jget params "esqlQuery" "esql")) (values (jget params "esqlQuery") "esql"))
          (t (error "Rule ~A has no query this function can edit." (jget rule "name"))))))

(defun rule-query (rule)
  (multiple-value-bind (object key) (rule-query-place rule) (gethash key object)))

(defun find-rules (name)
  "Print the alert rules whose names contain NAME, with their IDs and queries."
  (let ((body (kibana :get "/api/alerting/rules/_find"
                      :query `(("search" . ,name) ("search_fields" . "name") ("per_page" . "50")))))
    (loop for rule across (jget body "data")
          do (format t "~A  ~A~:[ (disabled)~;~]~%  ~A~%" (jget rule "id") (jget rule "name")
                     (eq (jget rule "enabled") t)
                     (clip (str:collapse-whitespaces
                            (or (ignore-errors (rule-query rule)) (jget rule "rule_type_id")))
                           300)))
    (jget body "total")))

(defun rule (id &key with-type)
  "Return alert rule ID as JSON safe to edit and PUT back, without secrets or
read-only fields such as rule_type_id.  WITH-TYPE keeps rule_type_id and
consumer, which CREATE-RULE needs but an update rejects."
  (let* ((live (kibana :get (rule-id-path id)))
         (type (jget live "rule_type_id"))
         (consumer (jget live "consumer"))
         (rule (put-safe live)))
    (when with-type
      (setf (gethash "rule_type_id" rule) type
            (gethash "consumer" rule) consumer))
    rule))

(defun rule-status (id)
  "Return rule ID's name, enabled, execution_status, last_run and next_run.
execution_status holds the last run's status and any error; last_run holds its
outcome and alert counts."
  (let ((live (kibana :get (rule-id-path id))))
    (obj "name" (jget live "name") "enabled" (jget live "enabled")
         "execution_status" (jget live "execution_status")
         "last_run" (jget live "last_run") "next_run" (jget live "next_run"))))

(defun check-rule-name (rule id name)
  (unless (string= (jget rule "name") name)
    (error "Rule ~A is named ~S, not ~S; refusing to change it." id (jget rule "name") name)))

(defun update-query (path rule id expected new)
  (let ((current (rule-query rule)))
    (unless (string= current new)
      (unless (string= current expected)
        (error "Rule ~A's query changed; refusing to update.  It is now:~%~A" id current))
      (multiple-value-bind (object key) (rule-query-place rule)
        (setf (gethash key object) new))
      (kibana :put path :json rule))
    (let ((live (rule-query (kibana :get path))))
      (unless (string= live new)
        (error "Rule ~A did not take the new query; it is:~%~A" id live))
      live)))

(defun update-message (path rule id expected new)
  (flet ((with-message (actions text)
           (remove-if-not (lambda (a) (equal (jget a "params" "message") text))
                          (coerce actions 'list))))
    (let ((targets (with-message (jget rule "actions") expected)))
      (cond ((and targets (not (string= expected new)))
             (dolist (a targets) (setf (gethash "message" (gethash "params" a)) new))
             (kibana :put path :json rule))
            ((and (null targets) (null (with-message (jget rule "actions") new)))
             (error "No action of rule ~A has the expected message; refusing to update." id))))
    (let ((live (jget (kibana :get path) "actions")))
      (when (and (not (string= expected new)) (with-message live expected))
        (error "Rule ~A still has the old message." id))
      (length (with-message live new)))))

(defun update-params (path rule id expected new)
  (let ((params (jget rule "params")))
    (flet ((same (a b) (string= (to-json a) (to-json b))))
      (unless (every (lambda (pair) (same (jget params (car pair)) (cdr pair))) new)
        (loop for (key . value) in expected
              unless (same (jget params key) value)
                do (error "Rule ~A's ~A changed; refusing to update.  It is now ~A."
                          id key (to-json (jget params key))))
        (loop for (key . value) in new do (setf (gethash key params) value))
        (kibana :put path :json rule))
      (let ((live (jget (kibana :get path) "params")))
        (loop for (key . value) in new
              unless (same (jget live key) value)
                do (error "Rule ~A did not take ~A; it is ~A." id key (to-json (jget live key)))
              collect (cons key (jget live key)))))))

(defun update-rule (id name place expected new)
  "Change PLACE of rule ID, which must still be named NAME, from EXPECTED to
NEW only while the live value still equals EXPECTED, then read the rule back
to verify.  When the live value already equals NEW, only verify.  PLACE is:
- :QUERY, the KQL of a search source rule, the Query DSL JSON string of an
  esQuery rule, or the ES|QL of an esqlQuery rule.  Return the live query.
- :PARAMS, with EXPECTED and NEW alists of (KEY . VALUE) params.  Values
  compare as JSON, so a threshold is a vector such as #(2).  Return the live
  values of NEW's keys as an alist.
- :MESSAGE, the Slack text of the actions whose message equals EXPECTED.
  Actions in other groups, such as recovered, keep their messages unless
  they also equal EXPECTED.  Return the number of actions with NEW; refuse
  when no action has EXPECTED or NEW."
  (let* ((path (rule-id-path id))
         (rule (put-safe (kibana :get path))))
    (check-rule-name rule id name)
    (ecase place
      (:query (update-query path rule id expected new))
      (:params (update-params path rule id expected new))
      (:message (update-message path rule id expected new)))))

(defun replace-rule-connector (id from to)
  "Point rule ID's actions that use connector FROM at connector TO, keeping
their groups, messages and frequency, then read the rule back to verify.
Return the number of actions changed."
  (let* ((path (rule-id-path id))
         (rule (put-safe (kibana :get path)))
         (actions (remove-if-not (lambda (a) (equal (jget a "id") from))
                                 (coerce (jget rule "actions") 'list))))
    (when actions
      (dolist (a actions) (setf (gethash "id" a) to))
      (kibana :put path :json rule))
    (let ((live (map 'list (lambda (a) (jget a "id")) (jget (kibana :get path) "actions"))))
      (when (member from live :test #'equal)
        (error "Rule ~A still uses connector ~A." id from))
      (count to live :test #'equal))))

(defun set-rule-enabled (id name enabled)
  "Enable rule ID when ENABLED is true, else disable it, while it is still
named NAME, and verify the change.  A disabled rule runs no checks and sends
no notifications.  Return ENABLED."
  (let ((path (rule-id-path id))
        (enabled (and enabled t)))
    (check-rule-name (kibana :get path) id name)
    (kibana :post (format nil "~A/~:[_disable~;_enable~]" path enabled))
    (let ((state (jget (kibana :get path) "enabled")))
      (unless (eq (eq state t) enabled)
        (error "Rule ~A is still ~:[disabled~;enabled~]." id (eq state t)))
      enabled)))

(defun internal-rule-request (method id &optional (suffix ""))
  (with-api-errors ("Kibana")
    (request method (format nil "~A/internal/alerting/rule/~A~A" *kibana-url*
                            (subseq (rule-id-path id) (length "/api/alerting/rule/")) suffix)
             :authorization (api-key) :timeout 60
             :headers '(("kbn-xsrf" . "true") ("x-elastic-internal-origin" . "Kibana")))))

(defun internal-rule (id)
  "Return rule ID from Kibana's internal API, which unlike the public one
includes snooze_schedule and is_snoozed_until."
  (internal-rule-request :get id))

(defun run-rule-soon (id name)
  "Ask Kibana to run rule ID, which must still be named NAME, within seconds
instead of at its next scheduled time.  The run sends notifications as a
scheduled one would.  Read the outcome with RULE-STATUS once its
last_execution_date changes."
  (check-rule-name (kibana :get (rule-id-path id)) id name)
  (internal-rule-request :post id "/_run_soon")
  t)

(defun iso-time (universal-time)
  (multiple-value-bind (s m h day month year) (decode-universal-time universal-time 0)
    (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0D.000Z" year month day h m s)))

;; https://www.elastic.co/docs/api/doc/kibana/operation/operation-post-alerting-rule-id-snooze-schedule
(defun parse-until (until)
  "Return UNTIL, a UTC time such as \"2026-12-03T03:00:00Z\", as a universal time."
  (let ((parts (or (and (stringp until)
                        (nth-value 1 (cl-ppcre:scan-to-strings
                                      "^(\\d{4})-(\\d\\d)-(\\d\\d)T(\\d\\d):(\\d\\d)(?::(\\d\\d))?(?:\\.\\d+)?Z$" until)))
                   (error "UNTIL must be a UTC time such as \"2026-12-03T03:00:00Z\", not ~S." until))))
    (encode-universal-time (parse-integer (or (aref parts 5) "0"))
                           (parse-integer (aref parts 4)) (parse-integer (aref parts 3))
                           (parse-integer (aref parts 2)) (parse-integer (aref parts 1))
                           (parse-integer (aref parts 0)) 0)))

(defun snooze-rule (id name until)
  "Snooze rule ID, which must still be named NAME, from now until UNTIL, a UTC
time such as \"2026-12-03T03:00:00Z\", and verify it.  The rule keeps running
but sends no notifications.  Return the snoozed-until time read back from
Kibana.  UNTIL NIL instead deletes every snooze schedule on the rule,
verifies that it is no longer snoozed and returns NIL."
  (let ((path (rule-id-path id))
        (end (and until (parse-until until)))
        (now (get-universal-time)))
    (when (and end (<= end now)) (error "UNTIL ~A is not in the future." until))
    (check-rule-name (kibana :get path) id name)
    (if end
        (kibana :post (format nil "~A/snooze_schedule" path)
                :json (obj "schedule" (obj "custom" (obj "start" (iso-time now)
                                                         "duration" (format nil "~Ds" (- end now))
                                                         "timezone" "UTC"))))
        (loop for schedule across (or (jget (internal-rule id) "snooze_schedule") #())
              do (kibana :delete (format nil "~A/snooze_schedule/~A" path (jget schedule "id")))))
    (let ((snoozed (jget (internal-rule id) "is_snoozed_until")))
      (cond ((and end (not (stringp snoozed)))
             (error "Rule ~A is not snoozed after the request." id))
            ((and (not end) (stringp snoozed))
             (error "Rule ~A is still snoozed until ~A." id snoozed)))
      (and end snoozed))))

;; https://www.elastic.co/docs/api/kibana/v8/operation/operation-post-alerting-rule-id
(defun create-rule (rule)
  "Create RULE, a JSON object with name, rule_type_id, consumer, schedule,
params and actions, and return its ID.  Refuse when a rule with the same name
exists.  Copy an existing rule's shape with (RULE ID :WITH-TYPE T).  Set \"enabled\" to NIL to create the rule
disabled; NIL encodes as JSON false, so leave out an action's frequency.throttle
rather than setting it to NIL, which Kibana rejects."
  (let ((name (jget rule "name")))
    (unless (stringp name) (error "RULE needs a name."))
    (when (find name (jget (kibana :get "/api/alerting/rules/_find"
                                   :query `(("search" . ,name) ("search_fields" . "name")
                                            ("per_page" . "100")))
                           "data")
                :key (lambda (r) (jget r "name")) :test #'string=)
      (error "A rule named ~S already exists; refusing to create another." name))
    (jget (kibana :post "/api/alerting/rule" :json rule) "id")))

(defun saved-object (type id)
  "Return the Kibana saved object of TYPE, such as \"dashboard\" or \"lens\", with ID."
  (unless (cl-ppcre:scan "^[a-z][a-z0-9_-]*$" type) (error "Bad saved object type ~S." type))
  (unless (cl-ppcre:scan "^[A-Za-z0-9_.:-]+$" id) (error "Bad saved object ID ~S." id))
  (kibana :get (format nil "/api/saved_objects/~A/~A" type id)))
