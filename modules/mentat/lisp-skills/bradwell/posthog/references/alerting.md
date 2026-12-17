# Error spikes and insight alerts

Insight alerts and Slack subscriptions are separate products; threshold
alerts expose no Kibana-style templates. Consult official PostHog docs
before changing them. Insight alerts check hourly at best unless the
organization has Boost (15 minutes) or Scale (real time). Creating one needs
insight:write and alert:write scopes (see KEY-SCOPES); billing endpoints need
an organization admin. (doc 'posthog "insight-alert") has a known-good body.
Alert on unique users per hour, not event count: one user's retries inflate
counts.

The issue-spiking Hog Function watches only error-tracking issues. Ordinary
events, such as client diagnostic events, never spike-alert, so moving a
failure from an exception to an event needs an insight alert on its rate.

Spike detection runs during ingestion and alerts within one to two minutes,
though the public docs say hourly; verify from data by comparing detected_at
in environments/ID/error_tracking/spike_events/ with the Hog Function's
log_entries (log_source 'hog_function', log_source_id its ID). An issue
spikes only when its 5-minute count clears both the absolute threshold and
the multiplier in environments/ID/error_tracking/spike_detection_config/, so
check them against real traffic. A suppressed issue drops its exceptions and
never spikes.
