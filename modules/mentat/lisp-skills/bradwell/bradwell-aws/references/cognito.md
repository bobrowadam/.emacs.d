# Assess Cognito sign-in and MFA rollout impact

1. Use the repo Cognito skill to resolve the pool. Compare GetUserPoolMfaConfig, DescribeUserPool and each client's refresh lifetime with Terraform. Enabling software tokens adds a method; check MfaConfiguration separately for enforcement.
2. Count by sign-in path, not just UserStatus: CONFIRMED users can have linked IdPs. Federation delegates authentication, not proof of MFA. For enrollment use AdminGetUser.UserMFASettingList; aggregate in memory without saving profiles.
3. Verify first sign-up, next password login, remembered devices and refresh separately in dev. Required MFA can still issue first-login tokens; check API enrollment gates too. Test automated clients that expect tokens instead of a challenge.
4. For factor changes check access-token permissions, not just UI prompts: SetUserMFAPreference accepts a scoped token, and verifying a new TOTP replaces the old one. Scope removal also affects device registration.
5. Lead with who sees what and when. Separate post-change security emails from optional rollout notices. Don't promise a logout date from one client's token lifetime.