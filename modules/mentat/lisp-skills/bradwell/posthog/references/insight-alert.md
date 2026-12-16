# Insight alert on an event's unique users

A known-good CREATE-INSIGHT-ALERT call that alerts when more than N unique users send
EVENT within an hour. Build the bodies with `mentat-http:parse-json` from JSON text.

```lisp
(posthog:create-insight-alert
 (mentat-http:parse-json "{\"name\": \"EVENT (unique users per hour)\",
  \"query\": {\"kind\": \"InsightVizNode\",
    \"source\": {\"kind\": \"TrendsQuery\", \"interval\": \"hour\",
      \"dateRange\": {\"date_from\": \"-24h\"},
      \"series\": [{\"kind\": \"EventsNode\", \"event\": \"EVENT\", \"math\": \"dau\"}]}}}")
 (mentat-http:parse-json "{\"name\": \"What happened: what on-call should check\",
  \"threshold\": {\"configuration\": {\"type\": \"absolute\", \"bounds\": {\"upper\": N}}},
  \"condition\": {\"type\": \"absolute_value\"},
  \"config\": {\"type\": \"TrendsAlertConfig\", \"series_index\": 0, \"check_ongoing_interval\": true},
  \"calculation_interval\": \"hourly\", \"enabled\": true,
  \"subscribed_users\": [USER_ID]}")
 :project-id 314262 :slack-workspace-id WORKSPACE :slack-channel-id CHANNEL :approved t)
```

- `"math": "dau"` counts unique users per interval, so one user's retries do not fire it.
- `check_ongoing_interval: true` evaluates the hour in progress, so the alert can fire before
  the hour ends.
- The alert name is the Slack message headline: say what on-call should do.
- `subscribed_users` takes numeric PostHog user IDs; `(posthog::api :get :us "users/@me/")`
  returns the key owner's `id`.
- Read the Slack workspace and channel IDs from the issue-spiking Hog Function's
  `slack_workspace` and `channel` inputs with GET-HOG-FUNCTION; it already posts to the
  on-call alerts channel.
- Verify with `(posthog:get-resource :alerts 314262 ALERT-ID)`: `enabled`, `state`,
  `destination_count` 1 and the threshold bounds.
