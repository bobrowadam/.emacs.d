(defpackage #:ios-apps
  (:use #:cl)
  (:documentation
   "Drive all from the shell; Bob only does Apple ID and phone steps.

1. Project: commit project.yml (XcodeGen), ignore the .xcodeproj; run
   xcodegen generate before xcodebuild. SwiftUI needs full Xcode; pure
   packages check with swift build.
2. Simulator: xcodebuild for 'platform=iOS Simulator,id=UDID', then simctl
   install/launch and io screenshot, headless. Design screens first with
   (doc 'ios-apps \"design\"), then iterate with
   (doc 'ios-apps \"simulator-ui\")
3. Signing: Bob adds his Apple ID in Xcode Accounts and creates an Apple
   Development cert. Read the Team ID as OU= from security
   find-certificate -c 'Apple Development' -p | openssl x509 -noout
   -subject. Set DEVELOPMENT_TEAM and bundle ID in project.yml; build with
   -allowProvisioningUpdates. Warn Bob of the first codesign keychain
   prompt: password, then Always Allow.
4. Device: first pairing needs a cable and Developer Mode. Install with
   devicectl device install app; verify with devicectl device info apps.
   Bob trusts the cert on first launch (VPN & Device Management). Free
   teams expire apps after 7 days: wrap the install in a script plus an
   Emacs command (compile buffer) whose device UDID is an explicit option
   in Bob's config.
5. Tailscale HTTPS: tailscale status must list the phone, else *.ts.net
   fails to resolve. Wrap tailscale serve --bg PORT in timeout 60:
   with Serve/HTTPS off it prints an enable link and blocks. A tokenless
   curl getting 401 proves the proxy works."))
