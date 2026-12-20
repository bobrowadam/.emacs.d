# Triage a new error-tracking issue or exception

1. Read the issue from system.error_tracking_issues by created_at; an event's
   $issue_name is not its issue's name, so join on $exception_issue_id.
2. Find its events by properties.$exception_issue_id; LIKE on
   toString(properties.$exception_values) finds older ones ($exception_message
   is often null). Events can lag the Slack post by minutes: if none match,
   requery shortly. A known message as a new issue is often just regrouping.
3. No $exception at all means a backend logger reported an error log. Find it
   in Elasticsearch: severity_number >= 17 around created_at, with message,
   service.name, attributes.userId and attributes.err.message, then read that
   user's logs for the turn and pods involved. Python services put the
   event name in message (file_processing_stage_failed has
   attributes.stage, file_id, user_id, attempt, error_type) but no stack:
   take it from $exception_list frames. Input errors retried to
   exhaustion are an error-mapping gap.
4. Report count, distinct users, first and last time and $current_url.
5. If it blocked a user action, follow that $session_id past the exception
   before calling it noise: list related exceptions and completion events
   (for chat, chat_response_finished and properties.outcome, which failed
   attempts also emit). A later success shows recovery, not which action
   fixed it; elements_chain in $autocapture and $pageleave names clicked
   controls, while replay clicks carry only node IDs.

Find the reporter from each $exception_list entry's mechanism.handled: true is
captureClientError or captureException; false is autocapture of an uncaught
error, so look for a missing catch. Parse $exception_list with JZON and list
in_app frames' resolved_name, source and line.

An OfficeApiError in the user's Word language, or an error whose frames are
all in appsforoffice.microsoft.com, came from Office itself; confirm no server 5xx and a later success from the same user.
