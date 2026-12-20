# Read when iterating on app UI in the simulator

Look at the UI yourself before redesigning; don't ask Bob for phone
screenshots.

1. Real data, no typing: in `#if DEBUG`, read pairing values (URL, token)
   from `ProcessInfo.processInfo.environment` and use them for that run
   only, not the Keychain. Launch with `SIMCTL_CHILD_NAME=…` variables;
   simctl strips the prefix. Pass the token through run-command's
   `:environment` from `auth-secret`, never as an argument, and wrap the
   call in handler-case so a backtrace can't print it. The simulator
   resolves *.ts.net through the Mac: on "hostname could not be found",
   `tailscale dns status` shows whether Use Tailscale DNS is off; ask Bob
   before `tailscale set --accept-dns=true`.
2. Reaching screens and actions: simctl can't tap or scroll, so add Debug
   env variables that push a screen onto `NavigationStack(path:)` after
   the first load or fire the action a tap would. Preset `@AppStorage` state, such as a chosen
   filter, with `xcrun simctl spawn booted defaults write BUNDLE KEY
   VALUE` before launch. To confirm a request reached Emacs, temporarily
   advise the bridge handler to record its arguments.
3. Loop: define build, launch and screenshot helpers in the kernel once and
   rerun them after each edit. Read the PNG only after the call that wrote
   it returns, never in the same parallel batch. After changing a local
   Swift package's API, also build its check targets; the app build skips
   them.
4. Install on the phone only once the simulator screenshots look right.

SwiftUI pitfalls:
- `.disabled` dims a row; use `.allowsHitTesting(false)` for rows that
  shouldn't be tapped but should look normal.
- Prepending rows to a scroll view jumps the reader; restore position
  with `ScrollViewReader.scrollTo` on the old first item's id, mapped to
  the view id that renders it when items are grouped into blocks.
- Inline-only `AttributedString(markdown:)` drops block structure; parse
  fences, headings, lists and quotes into separate views.
