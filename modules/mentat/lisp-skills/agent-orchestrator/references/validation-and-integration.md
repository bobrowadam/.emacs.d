# Validate the exact tip and merge approved work

Match validation to tip. Check local trunk ancestry, right-only cherry-pick log and squash
diff. Already landed? Verify cleanup instead. Dry-run git merge-tree --write-tree main BRANCH
even after branch tests; send conflicts back. Separate unfinished work via ready-only branch
from current main. Read acceptance.md, mentat-validation.md for Mentat and pr-merge.md for
PRs.

Before approved Mentat merge read (doc 'mentat-checks). Match reply IDs through last request,
read full report and recheck tip. Merge closes sessions. For standing owners merge a new
branch at verified tip instead, never move owner; notify them. From main defer
mentat-checks:merge in START-JOB lambda. Bind returned ID and wait sequentially, never guess.
Use its validation, activation and cleanup results; on failure check ancestry and live state
before retry. Scan its output for compiler warnings in files the branch touched and send them
to the owner: checks pass despite style warnings. Follow activation-and-cleanup.md.
