(defpackage #:mac-audio
  (:use #:cl)
  (:documentation
   "Read-only; Bob changes output. Check osascript get volume settings (volume, mute) and
system_profiler SPAudioDataType default output first. Calls and handoff can reset routing.
Check SPBluetoothDataType: connected but not default → Control Center > Sound > Output;
disconnected → System Settings > Bluetooth.

Background Sounds: check comfortSoundsEnabled in com.apple.ComfortSounds and last 10m of
heard process logs. Enabled can mean paused; recommend explicit on, not toggle.

Chimes: immediately trace afplay PPIDs to Emacs system-wide, including isolated tests. In
Bob's Emacs get recent mentat--buffer-attention-times IDs/times only; showing buffer or
restarting clears markers. Compare mentat-waiting-sound and mentat-inbox-urgent-sound;
match inbox received times and sessions JSONL mentat-prompt-run completions in same zone.
Multiple hidden runs can chime separately. Report evidence, not certainty: markers aren't
playback logs and short players vanish."))
