# Read replay metadata and console logs

- Preserve project, recording ID and the link's time parameters. Numeric t
  is seconds from recording start; timestamp is absolute Unix-ms or ISO.
- Correlate on UTC and $session_id, not timing alone.
- Check console capture, expiration, truncation and pagination; metadata and
  logs do not show what the user saw.
- For an exact interaction, read the snapshot API before asking Bob to sign
  in: (doc 'posthog "replay-snapshots"). Use an authorized browser skill for
  rendered playback. Never claim to have watched playback from metadata or
  unrendered snapshots.
