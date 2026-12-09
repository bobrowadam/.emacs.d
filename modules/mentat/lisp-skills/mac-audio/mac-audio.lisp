(defpackage #:mac-audio
  (:use #:cl)
  (:documentation
   "Diagnose missing, misrouted, or unexpected sound on Bob's Mac.
Read-only; Bob changes the output himself.

Missing or misrouted sound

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

Unexpected Mentat chimes

1. If Bob just heard it, record local time and read Emacs's
   `mentat--buffer-attention-times' with `emacs-eval' first. Return only
   recent session IDs and timestamps. This records successful hidden runs;
   showing the conversation or starting another run can clear the marker.
2. Compare live `mentat-waiting-sound' and `mentat-inbox-urgent-sound'.
   They can be identical. Use (doc 'inbox) and (inbox:items) to check for
   urgent items by `received' time, not the event's source time. Compare
   all times in the same zone.
3. Use (doc 'sessions) to resolve the candidate IDs and get their transcript
   paths. Check the JSONL tail for `mentat-prompt-run' records, not just
   session recency or individual model/tool turns. Several short runs in
   the same hidden session can produce separate chimes. Match the whole-run
   completion time to the attention marker and the reported sound.

Report the best-supported source and the evidence. A matching marker is
strong correlation, not a playback log; no player process afterward does
not rule out a short chime."))
