# Read when iterating on app UI in the simulator

Look at the UI yourself before redesigning; don't ask Bob for phone
screenshots.

1. Real data, no typing: in `#if DEBUG`, read pairing values (URL, token)
   from `ProcessInfo.processInfo.environment` and use them for that run
   only, without writing the Keychain. Launch with `SIMCTL_CHILD_NAME=…`
   variables; simctl strips the prefix. Pass the token through
   run-command's `:environment` from `auth-secret`, never as an argument,
   and wrap the call in handler-case so a backtrace can't print it.
2. Reaching screens and actions: simctl can't tap or scroll, so add Debug
   env variables (such as a session title) that push the screen onto a
   `NavigationStack(path:)` after the first load, or fire the action a
   tap or scroll would (such as loading an earlier page). To confirm the
   app hit the Emacs bridge, advise the bridge handler via emacs-eval to
   record its arguments, launch, then read and remove the advice.
3. Loop: define build, launch and screenshot helpers in the kernel once and
   rerun them after each edit. Read the PNG only after the call that wrote
   it returns; a parallel read races and fails. After changing a local
   Swift package's public API, also `swift build` the package: the app
   build skips its check targets, so their breakage goes unseen.
4. Install on the phone only once the simulator screenshots look right.

SwiftUI pitfalls:
- `.disabled` dims a row; use `.allowsHitTesting(false)` for rows that
  shouldn't be tapped but should look normal.
- Prepending rows to a scroll view jumps the reader; restore position
  with `ScrollViewReader.scrollTo` on the old first item's id, mapped to
  the view id that renders it when items are grouped into blocks.
- Inline-only `AttributedString(markdown:)` drops block structure; parse
  fences, headings, lists and quotes into separate views.
