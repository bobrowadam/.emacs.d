# Verify profile defaults, picker access and sign-in

Check exact installed Pi ID and each live mentat-pi-profiles :enabled-models vs
bob-mentat.el; global/subagent lists don't establish picker access. Change only target
:default-provider, :default-model and :default-effort. Resolve shared settings.json symlinks
before Pi edits. Check unrelated edits before reload. Before and after verify target and
untouched profiles via mentat--session-default-model and mentat--profile-option
:default-effort by directory.

Check caller environment without account payloads. Claude Google work sign-in uses claude
auth login --claudeai; --sso only for managed SSO. Resolve CLI first. Ask browser vs terminal
and error text only, never URL or code.
