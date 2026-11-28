;;; elasticsearch.el --- Elastic MCP and Kibana helpers -*- lexical-binding: t; -*-

;;; Commentary:
;; Credential-aware transport for legacy Elasticsearch helpers.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'request)
(require 'seq)
(require 'subr-x)
(require 'url)
(require 'mentat-emacs)

(defconst mentat-elastic-mcp-endpoint
  "https://bradwell-6e35cb.kb.us-east-1.aws.found.io/api/agent_builder/mcp"
  "Elastic Agent Builder MCP endpoint.")

(defvar mentat-elastic-mcp-auth-host "mcp.elastic.co"
  "Auth-source host containing the Elastic MCP API key.")

(defvar mentat-elastic-mcp-auth-user "bob"
  "Auth-source user containing the Elastic MCP API key.")

(defvar mentat-elastic-mcp--request-id 0
  "Last JSON-RPC request identifier used for Elastic MCP calls.")

(defun mentat-elastic-mcp--authorization (api-key)
  "Return an Authorization header value for API-KEY."
  (if (string-prefix-p "ApiKey " api-key)
      api-key
    (concat "ApiKey " api-key)))

(defun mentat-elastic-mcp--handle-response (success error status)
  "Handle an Elastic MCP response with SUCCESS and ERROR using STATUS."
  (let ((response-buffer (current-buffer)))
    (unwind-protect
      (condition-case err
          (if-let* ((request-error (plist-get status :error)))
              (funcall error
                       (format "HTTP/transport error %S (HTTP %s; response bytes %d)"
                               request-error
                               (if (boundp 'url-http-response-status)
                                   url-http-response-status "unknown")
                               (buffer-size)))
            (goto-char (point-min))
            (unless (re-search-forward "\r?\n\r?\n" nil t)
              (error "Elastic MCP response has no HTTP header terminator"))
            (let* ((payload (json-parse-buffer :object-type 'alist
                                               :array-type 'list))
                   (rpc-error (alist-get 'error payload)))
              (if rpc-error
                  (funcall error (format "Elastic MCP error: %S" rpc-error))
                (funcall success (alist-get 'result payload)))))
        (error (funcall error (error-message-string err))))
      (when (buffer-live-p response-buffer)
        (kill-buffer response-buffer)))))

(defun mentat-elastic-mcp--request
    (api-key tool arguments success error)
  "Call Elastic MCP TOOL with ARGUMENTS and callbacks using API-KEY."
  (let* ((request-id (cl-incf mentat-elastic-mcp--request-id))
         (url-request-method "POST")
         (url-request-extra-headers
          `(("Authorization" . ,(mentat-elastic-mcp--authorization api-key))
            ("Content-Type" . "application/json")
            ("Accept" . "application/json")))
         (url-request-data
          (let ((json-false :false)
                (json-null :null))
            ;; Keep nil as an empty object, as json-serialize did.
            ;; Registered calls decode arrays as lists, not vectors.
            (encode-coding-string
             (json-encode
              `((jsonrpc . "2.0")
                (id . ,request-id)
                (method . "tools/call")
                (params . ((name . ,tool) (arguments . ,arguments)))))
             'utf-8))))
    (url-retrieve mentat-elastic-mcp-endpoint
                  (apply-partially #'mentat-elastic-mcp--handle-response
                                   success error)
                  nil t t)))

(defun mentat-elastic-mcp--cancel-request (buffer)
  "Cancel the Elastic MCP request associated with BUFFER."
  (when (buffer-live-p buffer)
    (when-let* ((process (get-buffer-process buffer)))
      (delete-process process))
    (kill-buffer buffer)))

(defvar mentat-elastic-mcp-request-timeout 120
  "Seconds allowed for an authenticated Elastic MCP request.")

(defun mentat-elastic-mcp--starter (tool arguments)
  "Return a callback starter for Elastic MCP TOOL and ARGUMENTS."
  (lambda (resolve reject on-cancel)
    (let ((done nil) request credential-cleanup timer started)
      (cl-labels
          ((cleanup ()
             (when timer (cancel-timer timer) (setq timer nil))
             (when credential-cleanup (funcall credential-cleanup))
             (mentat-elastic-mcp--cancel-request request))
           (finish (callback value)
             (unless done
               (setq done t)
               (cleanup)
               (funcall callback value)))
           (fail (message)
             (finish reject
                     (format "Elastic MCP %s failed%s: %s" tool
                             (if started
                                 (format " after %.1fs" (- (float-time) started))
                               " before HTTP request")
                             message))))
        (funcall on-cancel (lambda () (setq done t) (cleanup)))
        (unless done
          (setq credential-cleanup
                (mentat-auth-source-secret-async
                 "Elastic MCP" (list mentat-elastic-mcp-auth-host)
                 (lambda (api-key)
                   (unless done
                     (setq started (float-time)
                           timer (run-at-time
                                  mentat-elastic-mcp-request-timeout nil
                                  (lambda ()
                                    (fail (format "request timed out after %ss"
                                                  mentat-elastic-mcp-request-timeout)))))
                     (condition-case err
                         (setq request
                               (mentat-elastic-mcp--request
                                api-key tool arguments
                                (lambda (value) (finish resolve value)) #'fail))
                       (error (fail (error-message-string err))))
                     (when done (cleanup))))
                 (lambda (reason) (finish reject reason))
                 :user mentat-elastic-mcp-auth-user))
          (when done (cleanup)))))))

(defconst mentat-elastic-search-base-url
  "https://bradwell-6e35cb.es.us-east-1.aws.found.io"
  "Bradwell Elasticsearch URL for field-filtered document reads.")

(defun mentat-elastic--document-request (api-key index body success reject)
  "Read INDEX with BODY using API-KEY and call SUCCESS or REJECT."
  (request
   (concat mentat-elastic-search-base-url "/" (url-hexify-string index)
           "/_search?filter_path=hits.hits._source,hits.total,"
           "timed_out,_shards.failed,error,status")
   :type "POST"
   :data (let ((json-false :false) (json-null :null))
           (encode-coding-string (json-encode body) 'utf-8))
   :headers `(("Authorization" . ,(mentat-elastic-mcp--authorization api-key))
              ("Accept" . "application/json")
              ("Content-Type" . "application/json"))
   :timeout 30
   :parser (lambda ()
             (json-parse-buffer :object-type 'hash-table :array-type 'array
                                :null-object :json-null :false-object :json-false))
   :success (cl-function
             (lambda (&key data &allow-other-keys)
               (condition-case err
                   (funcall success (mentat-kibana--json-string data))
                 (error (funcall reject (error-message-string err))))))
   :error (cl-function
           (lambda (&key response &allow-other-keys)
             (funcall reject
                      (format "Elasticsearch document read failed (HTTP %s)"
                              (request-response-status-code response)))))))

(defun mentat-elastic--read-documents-starter (index query source-fields limit)
  "Return a field-filtered read starter for INDEX and QUERY.
SOURCE-FIELDS must name explicit source fields.  LIMIT must be 1 through 100.
Validate inputs before retrieving credentials.  QUERY is a Query DSL object."
  (unless (and (stringp index)
               (string-match-p "\\`[-[:alnum:]_.*,]+\\'" index))
    (error "INDEX must be an index name or pattern, not a URL or path"))
  (unless (or (and (hash-table-p query) (> (hash-table-count query) 0))
              (and (consp query) (proper-list-p query)
                   (seq-every-p #'consp query)))
    (error "QUERY must be a non-empty Query DSL object"))
  (unless (and (consp source-fields) (proper-list-p source-fields)
               (seq-every-p
                (lambda (field)
                  (and (stringp field) (not (string-empty-p field))
                       (not (string-match-p "[*?]" field))))
                source-fields))
    (error "SOURCE-FIELDS must be a non-empty list of names without wildcards"))
  (unless (and (integerp limit) (<= 1 limit 100))
    (error "LIMIT must be an integer from 1 through 100"))
  (let ((body `((query . ,query) (_source . ,(vconcat source-fields))
                (size . ,limit) (track_total_hits . t) (timeout . "30s"))))
    (lambda (resolve reject on-cancel)
      (let (done response credential-cleanup timer)
        (cl-labels
            ((cleanup ()
               (when timer (cancel-timer timer) (setq timer nil))
               (when credential-cleanup (funcall credential-cleanup))
               (mentat-kibana--cancel-request response))
             (finish (callback value)
               (unless done
                 (setq done t)
                 (cleanup)
                 (funcall callback value)))
             (fail (reason) (finish reject reason))
             (start (api-key)
               (unless done
                 (condition-case err
                     (progn
                       (setq timer
                             (run-at-time
                              30 nil
                              (lambda ()
                                (fail "Elasticsearch document read timed out after 30s"))))
                       (setq response
                             (mentat-elastic--document-request
                              api-key index body
                              (lambda (value) (finish resolve value)) #'fail)))
                   (error (fail (error-message-string err))))
                 (when done (cleanup)))))
          (funcall on-cancel (lambda () (setq done t) (cleanup)))
          (unless done
            (setq credential-cleanup
                  (mentat-auth-source-secret-async
                   "Elasticsearch document read" (list mentat-elastic-mcp-auth-host)
                   #'start #'fail :user mentat-elastic-mcp-auth-user))
            (when done (cleanup))))))))

(defconst mentat-kibana-base-url
  "https://bradwell-6e35cb.kb.us-east-1.aws.found.io"
  "Bradwell Kibana base URL.")

(defconst mentat-kibana--read-only-rule-fields
  '("id" "rule_type_id" "consumer" "enabled" "execution_status"
    "monitoring" "created_by" "created_at" "updated_by" "updated_at"
    "api_key" "api_key_owner" "api_key_created_by_user" "revision"
    "running" "scheduled_task_id" "last_run" "next_run"
    "snooze_schedule" "mute_all" "muted_instance_ids"
    "muted_alert_ids" "notify_when" "throttle")
  "Kibana alert rule fields that must not be sent in an update.")

(defconst mentat-kibana--read-only-action-fields
  '("connector_type_id" "uuid")
  "Kibana alert action fields that must not be sent in an update.")

(defun mentat-kibana--rule-query-object (rule)
  "Return RULE's mutable KQL query object."
  (let* ((params (gethash "params" rule))
         (search (and (hash-table-p params)
                      (gethash "searchConfiguration" params)))
         (query (and (hash-table-p search) (gethash "query" search))))
    (unless (hash-table-p query)
      (error "Kibana rule has no searchConfiguration query object"))
    query))

(defun mentat-kibana--sanitize-rule (rule)
  "Make parsed Kibana RULE safe for display and PUT requests."
  (dolist (field mentat-kibana--read-only-rule-fields)
    (remhash field rule))
  (when (eq (gethash "alert_delay" rule) :json-null)
    (remhash "alert_delay" rule))
  (when (eq (gethash "tags" rule) :json-null)
    (puthash "tags" [] rule))
  (let ((actions (gethash "actions" rule)))
    (when (vectorp actions)
      (seq-doseq (action actions)
        (when (hash-table-p action)
          (dolist (field mentat-kibana--read-only-action-fields)
            (remhash field action))))))
  rule)

(defun mentat-kibana--json-string (object)
  "Return OBJECT as readable JSON while preserving null and false values."
  (decode-coding-string
   (json-serialize object
                   :null-object :json-null
                   :false-object :json-false)
   'utf-8))

(defun mentat-kibana--request-error (reject &rest response)
  "Reject a Kibana request with bounded details from RESPONSE."
  (let ((request-response (plist-get response :response))
        (data (plist-get response :data)))
    (funcall reject
             (format "Kibana request failed%s: %S%s"
                     (if request-response
                         (format " with HTTP %s"
                                 (request-response-status-code
                                  request-response))
                       "")
                     (plist-get response :error-thrown)
                     (if data (format "; response: %.1000S" data) "")))))

(defun mentat-kibana--request
    (api-key method path payload success reject)
  "Send an authenticated Kibana request and invoke SUCCESS or REJECT."
  (request
   (concat (string-remove-suffix "/" mentat-kibana-base-url) path)
   :type method
   :data (and payload
              (json-serialize payload
                              :null-object :json-null
                              :false-object :json-false))
   :headers `(("Authorization" . ,(mentat-elastic-mcp--authorization api-key))
              ("Accept" . "application/json")
              ("Content-Type" . "application/json")
              ("kbn-xsrf" . "true"))
   :parser (lambda ()
             (json-parse-buffer
              :object-type 'hash-table
              :array-type 'array
              :null-object :json-null
              :false-object :json-false))
   :timeout 30
   :success (cl-function
             (lambda (&key data &allow-other-keys)
               (funcall success data)))
   :error (apply-partially #'mentat-kibana--request-error reject)))

(defun mentat-kibana--cancel-request (response)
  "Cancel Kibana request RESPONSE when it is active."
  (when response
    (request-abort response)))

(defun mentat-kibana--request-starter (start)
  "Return an async starter that authenticates before invoking START."
  (lambda (resolve reject on-cancel)
    (let ((cancelled nil)
          credential-cleanup
          response)
      (setq credential-cleanup
            (mentat-auth-source-secret-async
             "Kibana" (list mentat-elastic-mcp-auth-host)
             (lambda (api-key)
               (unless cancelled
                 (condition-case err
                     (setq response (funcall start api-key resolve reject))
                   (error
                    (funcall reject (error-message-string err))))))
             reject
             :user mentat-elastic-mcp-auth-user))
      (funcall on-cancel
               (lambda ()
                 (setq cancelled t)
                 (when credential-cleanup
                   (funcall credential-cleanup))
                 (mentat-kibana--cancel-request response))))))

(defun mentat-kibana--rule-summary (rule)
  "Return bounded verification metadata for parsed Kibana RULE."
  (let ((actions (gethash "actions" rule)))
    `((id . ,(gethash "id" rule))
      (name . ,(gethash "name" rule))
      (updated-at . ,(gethash "updated_at" rule))
      (query . ,(gethash "query" (mentat-kibana--rule-query-object rule)))
      (schedule . ,(gethash "schedule" rule))
      (action-count . ,(if (vectorp actions) (length actions) 0)))))

(provide 'mentat-elasticsearch)
;;; elasticsearch.el ends here
