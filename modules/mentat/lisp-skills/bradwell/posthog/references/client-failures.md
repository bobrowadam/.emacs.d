# Triage client request failures and no-response alerts

## axios_request_failed
Select properties.status, axios_code, method, request_path, online,
public_error_code and trace_id; find the server span by trace_id, not a
LIKE scan on body.text, which takes minutes. A 5xx with no server
span never reached the pod (ALB or ingress blip). Check whether the service
was rolling over: MIN and MAX @timestamp of its logs BY k8s.pod.name and its
SIGTERM or draining log; requests routed to an exiting pod are the usual
cause. A 409 on a files-service Vault write is VaultMutationGate's retryable
busy response, not a fault. A 4xx whose public_error_code the client
already handles (user message plus its own event, such as
proposal_review_blocked) is a reporting gap: that connector call lacks the
code in expectedErrorCodes. For PROPOSAL_REVIEW_ACTIVE, read the file's
proposal_reviews rows with operation IS NOT NULL: an interrupted accept
blocks the document until it is 15 minutes old.

## api_request_no_response insight alert
1. GROUP BY distinct_id over the alert's hour (Asia/Jerusalem in the post):
   count, min and max time, groupUniqArray of request_path, axios_code and
   toString(online). Compare with the hourly unique-user baseline for 3 days.
2. Classify: online false means the browser was offline; ECONNABORTED is a
   client timeout; scattered minutes and one user repeating point to user
   networks, not the platform.
3. Rule out the backend in traces: server 5xx count BY service, requests per
   minute (a dip at the failure minutes is a real outage) and new pods via
   MIN(@timestamp) BY k8s.pod.name.
4. Check that affected users had later non-error events.
