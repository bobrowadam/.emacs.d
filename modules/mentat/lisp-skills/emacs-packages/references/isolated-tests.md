# Isolate package state in a separate Emacs

- Start -Q --init-directory TEMP. Set package storage and server socket paths inside TEMP
before requiring the package; verify them before the first write. Set mentat-registry-file
before (require 'mentat); its default is computed at load.
- In a separate daemon use absolute -L and -l paths. Check mode lines with format-mode-line
in the buffer.
- If unrelated ERT stubs fail after a live preview, compare with a fresh native cache: --eval
replacing only the first native-comp-eln-load-path entry with a new temp dir. Keep HOME so
Elpaca resolves.
