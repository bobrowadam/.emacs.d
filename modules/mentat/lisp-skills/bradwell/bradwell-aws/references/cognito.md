# Assess Cognito sign-in and MFA rollout impact

1. Resolve the pool with the cognito skill. Compare GetUserPoolMfaConfig, DescribeUserPool and client refresh lifetimes with Terraform. Enabling software tokens adds a method; MfaConfiguration sets enforcement.
2. Count by sign-in path, not UserStatus: CONFIRMED users can have linked IdPs, and federation doesn't prove MFA. Read enrollment from AdminGetUser.UserMFASettingList in memory; save no profiles.
3. In dev, test first sign-up, next password login, remembered devices and refresh separately. Required MFA can still issue first-login tokens; check API enrollment gates too. Password automation gets a challenge, not tokens: research-py evals (`--auth cognito`) and gist-browser profiles.
4. Previews don't apply branch Terraform; testing a new pool setting needs a manual shared dev-pool change: ask Bob first. Read get-user-pool-mfa-config and resend its SMS settings with set-user-pool-mfa-config, which disables omitted factors.
5. For factor changes check token permissions, not just UI prompts: SetUserMFAPreference accepts a scoped token, and verifying a new TOTP replaces the old one. Scope removal also affects device registration.
6. Lead with who sees what and when. Separate post-change security emails from optional rollout notices. Don't promise a logout date from one client's token lifetime.
