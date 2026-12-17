# Isolate state and verify both halves of a UI fix

-Q isolates processes, not files/network. MENTAT-INSTANCE redirects registry only. For full
isolation use ISOLATED-BMACS; before loading Mentat set private HOME, user-emacs-directory,
registry, XDG and PI_CODING_AGENT_DIR. Set mentat-pi-program /usr/bin/false for render-only,
verify home and registry before events. Frames: no-accept-focus, no-focus-on-map, z-group
below.

SYMBOL-FILE may point at rebuilt code. Check both Mentat merge and git log bob..BRANCH in
/Users/bob/source/emacs, installed ~/Applications/Bmacs.app rebuild. Log removed temporary
effects for restoration in todo.org. With approval stage merged fix via kernel job there:
python3 admin/bmacs/manage.py prepare /Users/bob/source/emacs-build --signing-identity 'Bmacs
Local Development'. Give Bob printed install command for Terminal; refuses Emacs ancestor and
immediately quits/reopens, interrupting work.
