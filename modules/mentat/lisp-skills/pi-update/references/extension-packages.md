# Pi npm extension packages: diagnosis and repair

Use this when a profile's provider or extension is missing at startup. Signs
include `Unknown provider "X"` from Pi, Mentat's `Model not found: X/...`, or
a Mentat discovery error right after Pi starts.

## Where Pi installs `npm:` sources

- An npm source in a profile's `settings.json` `packages` has user scope. It
  is installed in `<agent-dir>/npm/node_modules/<name>`.
- `--extension npm:<spec>` on the command line has temporary scope. It is
  installed in `<agent-dir>/tmp/extensions/npm/<hash>/node_modules/<name>`.
  Mentat starts sessions and discovery runtimes with `--no-extensions` and
  then `--extension` for each selected extension, so they use this temporary
  copy, not the user-scope one.
- Each profile directory (`PI_CODING_AGENT_DIR`) has its own copies. One
  profile can be broken while another works with the same package version.

## Isolated check (no model call, no session)

Compare the profiles with the selected-extension path Mentat uses:

    PI_CODING_AGENT_DIR=<agent-dir> pi --no-extensions \
      --extension npm:<pkg>@<ver> --list-models <provider>

Run it with the Node `bin` directory live Emacs uses on `PATH`. The kernel's
PATH may not have it. If it fails for one profile and works for another, or
works without `--no-extensions`, look at that profile's temporary copy. To
reproduce RPC startup, run `pi --mode rpc --no-session` with tools that
exclude `lisp`, so the Lisp kernel extension never attaches. Then send only
`get_state` or `get_commands`.

## Truncated install

- A package directory with no `package.json` loads nothing. Pi still treats
  the directory as installed. npm's hidden lockfile
  (`node_modules/.package-lock.json`) still records the version, so the
  reinstall prints `up to date` and never repairs it.
- Compare it with another profile's copy. Use `diff -rq` on the user-scope
  copies and `ls` on the temporary ones.
- Repair, with Bob's approval: delete only the broken
  `.../node_modules/<name>` directory while no Pi process is starting
  (`pgrep -fl 'pi --mode rpc'`). Pi's next start reinstalls it. Running
  sessions already have the code loaded and are unaffected. Then repeat the
  isolated check.
- Likely cause: many Pi processes starting at once (mass restart or reload)
  race on the same temporary npm directory.
