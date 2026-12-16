(defpackage #:model-integrations
  (:use #:cl)
  (:documentation "Integrate local and hosted models and subscription-backed agents into clients.

1. Read the provider's current official authentication and integration docs.
   Identify whether the user wants local inference, metered API access, or a
   subscription. For subscription comparisons, check the provider's plan
   terms and usage estimates for the same speed, effort and baseline model.
   Separate included usage from purchased credits and API rates. Report each
   reset window separately: a five-hour message estimate doesn't establish
   a weekly multiplier or equal runtime on the user's workload.
   A model catalog is not evidence that either transport or login works.
   Prefer the documented integration that owns login and refresh over
   copying credentials or porting a private endpoint. An agent subprocess
   owns its tools and approvals; don't present it as a raw model provider
   with the host's tool loop unless that contract is actually implemented.
2. Verify the subprocess's effective profile before asking for another
   login. Test from the caller's environment, not just an interactive shell.
   Verify the account without printing credentials or full account payloads.
   For an existing Pi provider in Mentat, verify the exact provider/model ID
   in the installed Pi catalog. Compare bob-mentat.el with the live allowlists
   by passing this Elisp to emacs-eval:
     (mapcar (lambda (p) (cons (car p) (plist-get (cdr p) :enabled-models)))
             mentat-pi-profiles)
   Check each intended profile independently: a global or subagent list
   doesn't establish picker access. Check for pending edits before loading
   the config, since a full reload can activate unrelated changes.
   For a Mentat-only profile default, change :default-provider, :default-model
   and :default-effort on that profile in bob-mentat.el, not the fallback or
   Pi settings. Resolve settings.json symlinks before any Pi-level edit:
   different profile directories can share one file. Before and after applying
   the change, verify both the target and untouched profiles in live Emacs:
     (mapcar (lambda (p)
               (let ((dir (expand-file-name (plist-get (cdr p) :directory))))
                 (list (car p) (mentat--session-default-model dir)
                       (mentat--profile-option dir :default-effort mentat-default-effort))))
             mentat-pi-profiles)
   For Claude Code, match the browser sign-in flow: use `claude auth login
   --claudeai` for Continue with Google and select the work Google account.
   Use `claude auth login --sso` only for organization-managed SSO, even
   when Google is the identity provider. Resolve a CLI login failure before
   changing the host client; ask whether the error appeared in the browser
   or terminal, and request error text only, never the login URL or code.
3. Smoke-test a harmless streamed turn through the official transport,
   then through the host's actual request entry point. Use a disposable
   directory, an ephemeral read-only turn, and no approvals for the probe.
   Distinguish a successful transport probe, a host-level test, live
   activation, and setup that survives restart in the handoff.
4. Before designing on a provider API feature, such as deferred tool
   loading or prompt caching, probe it live through the endpoint the
   product actually calls, such as a cloud proxy like Bedrock, for each
   model family in use. A proxy can accept a parameter and ignore it, and
   the vendor's docs describe its own API, not the proxy. Measure the
   effect from the response's usage fields with the feature on and off,
   not from a 200. Write the probe as a Python script in a private temp
   directory, run it with the project's environment and python -I, and
   pass the API key only in that process's environment.
5. To choose or migrate an agent runtime embedded in a service, read the
   package's shipped docs before planning: npm pack it into a new temp
   directory and grep the README headings, the exported subpaths in
   package.json, and the .d.ts of storage or provider modules. Bob's
   follow-up questions settle on deployment fit, so answer them in the
   first plan: storage backends versus the service's own database,
   writers per store and how several replicas would work, what the
   runtime gains with ephemeral storage, and the native alternative in
   the service's own framework. Check the service for other per-pod
   state, such as in-memory dedup sets and startup pollers, before
   claiming it can scale out.

Keep design recaps brief: lead with the cause and chosen fix, then give
one measured result and the remaining limitation. Label dev probes versus
production samples and give the numerator and denominator for rates.

See references/agent-runtimes.md for pi-durable and Effect AI facts used
when choosing a runtime for a service.
See references/local-inference.md for sizing, connecting, and comparing
local models through Mentat.
See references/codex-app-server.md for Codex profiles and a turn probe.
See references/tool-deferral.md for loading tool schemas on demand per
provider and checking that the prompt cache survives.
See references/prompt-cache-and-token-counting.md for turn-start cache
misses, placing injected context such as pins and per-run goals,
input-token estimates, subscription token burn, compaction cost replay,
token jumps after
a Pi model switch, and sizing Bedrock TPM headroom before a model switch.
See references/model-migration-audit.md to map a new model's prompting or
migration guide onto Bradwell's call paths and measure stop reasons.
For interactive latency evals, Bob wants three timings beside the answer,
all from send or rerun: first streamed answer text received by the client,
first visible answer text and total time. Keep provider timings separate.
Run the obvious next measurement without asking, but propose a change to
a product's model, effort or route, such as a response mode's settings,
and wait for Bob's go-ahead: it sets direction, even in local dev.
When evals already settled a mode's model and effort, keep them and look
for speed elsewhere, such as fewer tool rounds, prefetching and perceived
latency, rather than re-proposing a cheaper effort.
See references/model-latency-comparison.md to compare models or effort
levels, find where production turns spend their time, trace bursty
streaming from raw HTTP through the UI, and tell provider stalls apart
from thinking time.
See references/tool-use-probes.md to watch how a model uses a candidate
tool through a Bedrock converse loop run from the kernel, before building it.
See references/bridge-prompt-capture.md for diagnosing Pi-to-Claude Bridge
prompt mismatches and verifying and applying a bridge upgrade.
See references/profile-startup-failures.md when a profile's new sessions
fail in discovery or a provider does not register. A discovery timeout
can mean Pi exited at startup."))
