(defpackage #:mac-audio
  (:use #:cl)
  (:documentation
   "Diagnose missing or misrouted sound on Bob's Mac before blaming an app,
a toggle or a device.  Read-only; Bob changes the output himself.

1. Check the system output first.  A phone call or Continuity handoff can
   leave output muted or routed to the built-in speakers, so a source that
   is playing, or headphones that show as connected, are still silent:

     osascript -e 'output volume of (get volume settings)' \\
               -e 'output muted of (get volume settings)'
     system_profiler SPAudioDataType | grep -B3 'Default Output Device: Yes'

2. For Bluetooth headphones, read their state:

     system_profiler SPBluetoothDataType

   Connected but not the default output means Bob picks them in Control
   Center > Sound > Output; not listed as connected means reconnect them
   in System Settings > Bluetooth.

3. Only then check the source.  For Background Sounds (bob-background-sounds
   in ~/.emacs.d/modules), the setting is comfortSoundsEnabled in the
   com.apple.ComfortSounds defaults domain and the player is the heard
   process; its log shows whether playback started:

     log show --last 10m --predicate 'process == \"heard\"' --style compact

   The setting can read on while macOS has paused playback, so toggling
   turns it off.  Use the explicit on command to restart playback.

Report the actual cause and the one action Bob takes, not a guess from the
first plausible signal."))
