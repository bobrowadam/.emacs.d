# Run approved private chat replays

Check runs/<dataset> config SHA/label, results count and estimated_cost_usd. Refresh baseline
after prompt changes. Prefer whole set, explicit repetitions and multiplied cost. Use
scripts/run_chat_replay_eval.py with confirmed private stack and deployment label. Never
upload customer data. Before authorized sensitive replay disable BACKGROUND_MEMORY_ENABLED
and LANGFUSE_TRACING_ENABLED, verify rollout and pod settings; restore afterward. Never
restart during another eval.

After stack reset move stale local/DATASET cache and failed run aside, never purge frozen
dataset. Run seeding as job. Compare flipped criteria and inspect judge reasoning. One task
driving pilot gap isn't evidence of improvement.
