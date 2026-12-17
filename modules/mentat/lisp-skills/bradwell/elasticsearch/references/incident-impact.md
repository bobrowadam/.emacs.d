# Size an incident's impact

Start with service health, then trace metrics and correlated logs; use log
rate analysis for volume changes. Count affected and eligible requests over
the same window, environment and route; count requests, not log lines.
Separate failed attempts, successful retries and requests that only overlapped
a stall; split interactive from background. Overlap doesn't prove latency.
Say what telemetry is missing. Include markdown_link for cases. Don't check
workflow status right after invoking one; wait for Bob.
