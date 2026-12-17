# Posting to Slack

POST-MESSAGE always marks a message as Mentat's: a fallback prefix for
notifications, a footer saying Mentat sent it on Adam's behalf, and a fake
quote.

- **Fake quote:** invent a fresh, funny one for each message, a short
  engineering or office joke misattributed to a famous historical figure,
  and pass it as `:fake-quote`, such as
  `'("In the middle of every difficulty lies a merge conflict." "Albert Einstein")`.
- **Style:** lead with the ask or the point, keep it to a few short lines,
  and use Slack formatting (*bold*, bullets) for what matters most.  Add
  detail only when the reader needs it to act.
- **URLs:** write URL templates without a scheme or angle brackets, such
  as dev-OWNER-BRANCH.dev.gist.legal.  Slack links https://... up to the
  first < and garbles the rest, even in code.
- **DMs:** address a person by Slack display or real name, such as
  "@Shush", never a GitHub login, which Slack does not know.  When unsure,
  resolve it first with `(slack::user-id "@name")`.
- **Threads:** pass `:thread-ts`.
- **Bot:** pass `:as-bot t` only when Bob asks for the bot.  The bot cannot
  read DM replies.
