# Compare overlapping PRs and recommend merge order

Check named siblings and Bob's open PRs by files, fetch pinned heads and compare shared
hunks. Describe overlap, unique behavior and recommendation. Search issue ID across all PR
states and inspect fetched origin/main rather than stale checkout.

Check reviews and inline comments. If Bob's approval matches head and all feedback is
answered, suggest landing his first and teammate rebasing without duplication. If unapproved
and covered elsewhere suggest reviewing theirs, commenting unique points and closing his
while keeping branch. Each remote action requires authorization.
