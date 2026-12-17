# Slack app setup and tokens

The app is bob (A0CR09MHL6L) in the Gist workspace.  Change scopes at
https://api.slack.com/apps/A0CR09MHL6L/oauth and click Reinstall to Gist,
which keeps the bot token.

Bob saves tokens in authinfo himself; never ask him to paste one.  The bot
token (xoxb-) is login bob.  A user token (xoxp-), from User Token Scopes on
the same app, posts and reads as Bob; it is login bob-user.

- **Verify a token:** call auth.test through REQUEST, compare user_id and
  bot_id across logins, and read the X-OAuth-Scopes response header.  A
  copied token is easily the bot one.  AUTH-SECRET returns a secret object,
  so never SUBSEQ or print it.
- **Invites:** a private channel is invisible to CHANNEL-ID, and a public
  one answers not_in_channel, until Bob runs /invite @bob there.
- **Bot authors:** messages with only bot_id, such as Kibana's, show the
  bot ID as author until the bot token has users:read, which bots.info
  needs.
- **Rate limits:** Slack answers 429; the poller waits Retry-After and
  backs off on other failures.
