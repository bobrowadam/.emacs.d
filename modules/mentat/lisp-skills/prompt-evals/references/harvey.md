# Check document deliverables with Harvey Labs

Read evals/harvey_labs README. Not general chat or library search coverage. Run
scripts/run_harvey_labs_eval.py --pilot before --all, select --task by behavior. Use kernel
job with heartbeat and external --runs-root to avoid redeploy. Set PYTHONDONTWRITEBYTECODE=1.
Confirm served prompt hash for each arm; preserve work, swap only changed product files on
clean checkout, wait rollout, verify and restore. Never restart task dev from second
checkout; wipes namespace.

Run score_harvey_labs_eval.py --dry-run first. Use authorized project settings in child
environment only. Verify Bedrock endpoint and initial scores.jsonl verdicts; dry run misses
ungraded configuration failures. Separate known baseline failures.
