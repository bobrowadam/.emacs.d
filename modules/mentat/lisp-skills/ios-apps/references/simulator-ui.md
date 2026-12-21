# Read when iterating on app UI in the simulator

Look at the UI yourself before redesigning; don't ask Bob for phone
screenshots.

1. Real data, no typing: in `#if DEBUG`, read pairing values (URL, token)
   from `ProcessInfo.processInfo.environment`. Launch with
   `SIMCTL_CHILD_NAME=…` variables; simctl strips the prefix. Pass the
   token via run-command's `:environment` from `auth-secret`, never as an
   argument, inside handler-case. On "hostname could not be found" for
   *.ts.net, `tailscale dns status` shows whether Use Tailscale DNS is
   off; ask Bob before `tailscale set --accept-dns=true`.
2. Reaching screens: simctl can't tap or scroll, so add Debug env
   variables that push onto `NavigationStack(path:)` or fire the action a
   tap would. Preset `@AppStorage` with `xcrun simctl spawn booted
   defaults write BUNDLE KEY VALUE`. To confirm a request reached Emacs,
   briefly advise the bridge handler to log its arguments.
3. Loop: kernel helpers for build, launch and screenshot, rerun after
   each edit. The build helper boots a device itself: if none is booted,
   an empty UDID fails with "missing value for key 'id'". Take one from
   `simctl list devices available | grep iPhone` and `simctl boot` it.
   Read the PNG in a later step than the call that writes it, or you see
   ENOENT or the previous image. After changing a local package's API,
   also build its check targets; the app build skips them.
4. Install on the phone only once the simulator screenshots look right.
   For motion or stutter, read (doc 'ios-apps "motion").

SwiftUI pitfalls:
- `.disabled` dims a row; use `.allowsHitTesting(false)` to keep it
  looking normal.
- Prepending rows jumps the reader; restore with
  `ScrollViewReader.scrollTo` on the old first item's (or block's) id.
- Inline-only `AttributedString(markdown:)` drops blocks; render
  fences, headings, lists and quotes as separate views.
