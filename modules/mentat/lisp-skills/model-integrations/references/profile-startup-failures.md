# Profile startup and provider-registration failures

For "command discovery timed out", "Model not found" or "Unknown provider" in one profile.

1. Read *Messages*, mentat-skill-discovery-timeout and the profile's mentat-pi-profiles
entry. Order errors against reloads.
2. Get discovery args: (append (mentat--session-default-arguments DIR)
(mentat--session-selected-extension-arguments DIR) '("--no-session")).
3. A timeout can hide a startup crash; check whether Pi exited.
4. Reproduce from a /tmp Node probe: pi --mode rpc with those args and PI_CODING_AGENT_DIR,
sending only get_state and get_commands. Drop lisp from tools. Use absolute Node and pi paths.
5. Bisect with pi --no-extensions --extension SOURCE --list-models PROVIDER across profiles.

Mentat's --extension npm: sources install in DIR/tmp/extensions/npm/<hash>, not the settings
copy. A truncated install without package.json reports up to date and silently loads nothing.
Removing it forces reinstall: get Bob's approval and do it while no session in that profile
is starting.
