# Read when iterating on app UI in the simulator

Look at the UI yourself before redesigning; don't ask Bob for phone
screenshots.

1. Real data, no typing: in `#if DEBUG`, read pairing values (URL, token)
   from `ProcessInfo.processInfo.environment` and use them for that run
   only, without writing the Keychain. Launch with `SIMCTL_CHILD_NAME=…`
   variables; simctl strips the prefix. Pass the token through
   run-command's `:environment` from `auth-secret`, never as an argument,
   and wrap the call in handler-case so a backtrace can't print it.
2. Reaching screens: simctl can't tap, so add a Debug env variable (such as
   a session title) that pushes the screen onto a `NavigationStack(path:)`
   after the first load.
3. Loop: define build, launch and screenshot helpers in the kernel once and
   rerun them after each edit. Read the PNG only after the call that wrote
   it returns; a parallel read races and fails.
4. Install on the phone only once the simulator screenshots look right.

Look: Bob wants Mentat apps to feel like his Emacs. Read his theme with
emacs-eval (`custom-enabled-themes`, foreground/background of default,
markdown-*, font-lock-* faces) and port that palette into one Theme.swift,
forcing `.preferredColorScheme` to the theme's mode, instead of system
colors.

SwiftUI pitfalls:
- `.disabled` dims a row; use `.allowsHitTesting(false)` for rows that
  shouldn't be tapped but should look normal.
- Inline-only `AttributedString(markdown:)` drops block structure; parse
  fences, headings, lists and quotes into separate views.
