# Audit a Claude subscription profile's token burn

1. Confirm accounts with CLAUDE_CONFIG_DIR=DIR claude auth status and running bridges'
CLAUDE_CONFIG_DIR.
2. Filter DIR/projects/*/*.jsonl by a stated UTC window. Skip synthetic and zero-usage rows;
dedupe .message.id globally. A file's first usage row can be inherited.
3. Match cache writes and reads to Pi cacheWrite and cacheRead by time, model and cwd; leave
uncertain matches unassigned. Split learning reviews and side conversations by triggering
prompt. Match forks by unique tool-call IDs. Split starts by measured prefix reads.
4. Count actual Pi compaction entries; compare tokensBefore with the next prompt's total.
Check gaps, model switches, Ledger thresholds and reserveTokens.
5. For shared histories, find the first differing record UUID and compare blocks there;
report lengths and markers, not text. Check bridge sync logs.
6. Price writes by TTL and reads by model. Label API equivalents separately from subscription
usage.

After compaction the bridge starts a new transcript: cd into the project dir (names start
with -), take the newest file and print per-request writes and reads through uniq. Extension
messages reinserted after the summary are invisible to Pi's count; find them with rg in
pi-extensions/.
