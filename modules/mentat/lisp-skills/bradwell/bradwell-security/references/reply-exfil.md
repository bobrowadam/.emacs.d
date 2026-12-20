# Trace links and images in agent replies

Threat: injected text gets the agent to write a URL that carries private
data. Check every renderer before proposing anything, because some may
already block it.

1. Images. Check the email `toHtml` Marked renderer in agents-service,
   the client `markdownSanitizeSchema`, WhatsApp `preview_url` and how
   Teams handles markdown.
2. Links. Chats `formatReferences` in `channel-turns` is the step all
   channels share, so enforce there. It rewrites `[label](url)` but
   ignores bare URLs, and GFM and mail clients link those again. Showing a
   URL as text doesn't neutralize it.
3. Email links leak without a click: mail gateways such as Safe Links and
   Mimecast fetch URLs when mail arrives.
4. Web citations are legitimate. The `research` tool returns
   `sources[].url`, but tool results never reach chats; only
   `data-tool-call` statuses stream. A provenance allowlist (same origin
   as `APP_BASE_URL`, plus URLs exactly as the turn's tools returned them)
   needs research-py to send those URLs to chats in a data part.
   Stripping query strings fails, because the path can carry data too.
   Allowing URLs copied verbatim from inputs is safe: they predate the
   private data. Only agent-built or edited URLs are lost. The database
   can't measure that split, because tool results aren't stored.
5. Flag the server-side fetches the `research` sub-agent makes as a
   separate exfiltration path.
