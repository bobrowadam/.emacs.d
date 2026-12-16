# Diagnose missing npm providers or extensions at startup

Each `PI_CODING_AGENT_DIR` has separate installs:

- `settings.json` packages: `npm/node_modules/<name>`.
- Mentat discovery and sessions use `--no-extensions` plus explicit `--extension` selections: `tmp/extensions/npm/<hash>/node_modules/<name>`.

Compare profiles with live Emacs's Node `bin` on PATH:

    PI_CODING_AGENT_DIR=<dir> pi --no-extensions \
      --extension npm:<pkg>@<ver> --list-models <provider>

For RPC startup use `pi --mode rpc --no-session`, exclude `lisp` from tools to avoid attaching the kernel, and send only `get_state` or `get_commands`.

If only one profile fails, compare its temporary copy with a working one. Concurrent starts can leave a directory without `package.json`. Pi sees it as installed and npm's hidden lockfile can report it current.

With Bob's approval, check `pgrep -fl 'pi --mode rpc'` and ensure no Pi process is starting. Delete only the broken `node_modules/<name>` directory. Repeat the isolated check to reinstall and verify.
