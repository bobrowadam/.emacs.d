(defpackage #:ios-apps
  (:use #:cl)
  (:documentation
   "Drive all from the shell; Bob only does Apple ID and phone steps.

1. Project: commit project.yml (XcodeGen), ignore the .xcodeproj, and run
   xcodegen generate before xcodebuild. SwiftUI needs full Xcode; check
   pure packages with swift build.
2. Simulator: xcodebuild for 'platform=iOS Simulator,id=UDID', then simctl
   boot/install/launch and simctl io UDID screenshot, headless.
3. Signing: Bob adds his Apple ID in Xcode Accounts and creates an Apple
   Development cert. Read the Team ID as OU= from security
   find-certificate -c 'Apple Development' -p | openssl x509 -noout
   -subject. Set DEVELOPMENT_TEAM and bundle ID in project.yml; build with
   -allowProvisioningUpdates. Warn Bob the first codesign raises a keychain
   prompt: login password, then Always Allow.
4. Device: first pairing needs a cable and Developer Mode. Install with
   devicectl device install app; verify with devicectl device info apps.
   Bob trusts the cert on first launch (VPN & Device Management). Free
   teams expire apps after 7 days, so once a device install works, wrap it
   in a script and an Emacs command (compile buffer) taking the device UDID
   from an explicit option in Bob's config; he wants a command, not steps.
5. Tailscale HTTPS: confirm tailscale status lists the phone (*.ts.net DNS
   errors mean it doesn't). Wrap tailscale serve --bg PORT in timeout 60:
   with Serve/HTTPS off it prints an enable link and blocks. A tokenless
   curl returning 401 proves the proxy works."))
