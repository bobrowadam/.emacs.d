# Fix Langfuse timeouts behind Twingate

Prod and dev Langfuse are private: their public DNS names resolve to
internal `10.x` AWS addresses, which only work through Twingate.
Twingate's resolver returns its own `100.96/12` tunnel addresses instead.

When a request times out:

1. Compare `dscacheutil -q host -a name langfuse.gist.legal` with
   `dig +short langfuse.gist.legal @100.95.0.251` (Twingate's resolver).
   A `10.x` answer from the system resolver means another resolver wins.
2. `route -n get <ip>` confirms it: `10.x` leaves over `en0`, not
   Twingate's `utun`.
3. Prove the tunnel works with
   `curl --resolve langfuse.gist.legal:443:<twingate-ip> .../api/public/health`.
4. The usual culprit is Tailscale's MagicDNS, which puts
   `100.100.100.100` ahead of Twingate in `scutil --dns`. With Bob's
   approval, run `tailscale set --accept-dns=false`. The Mac then stops
   resolving `*.ts.net` names, but other devices still reach it over
   Tailscale. Undo it with `--accept-dns=true`. Flush with
   `dscacheutil -flushcache` and retry.

Elasticsearch is public, so it can work while Langfuse fails.
