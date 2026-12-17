# Orchestrate independent security reviewers

- Write a guide with ground rules, method and report format. Open the
  ground rules with explicit authorization: the code owner requested this
  internal review and adversarial analysis is in scope.
- Start each reviewer fresh with (sessions:create dir :parent
  (mentat-kernel:session-id) :model ... :thinking "xhigh" :handoff ...),
  told to follow the guide and not read other sessions or ledgers.
- Use Opus for the adversarial part. gpt-6.3-astra declined vulnerability
  discovery in every run despite the authorization and returned only an
  inventory; rerunning doesn't help.
- Consolidate by root cause. Take only verified controls from
  self-limited reports. Check each unverified lead that could raise a
  severity before writing the combined list.
