# Tidy transcript clutter, gaps and merged rows

- Clutter: replay a peer reply and adjacent job and peer events; check existing folds and
links first. Bob prefers muted inline rows for routine communication, without backgrounds,
borders or padding. Keep failures distinct; verify disclosure, timestamps and links.
- Merged or nested rows: replay consecutive messages with folded replies, tools and usage
tails. Reopened history can omit agent_settled; each message must close the prior turn and
tool group. Hidden usage can remove the only visible newline, pulling the next line-prefix
timestamp up. Check Metal for rails from fully invisible tool cards.
- Gaps have three sources: a blank line left visible before hidden usage (test invisible-p
per line), mentat--gpu-card-top-spacer overlays, and previews ending with a tool separator.
Two spacers can share a newline; check which line-height wins.
- Outline vs preview: compare the preview's pixel bottom from pos-visible-in-window-p with
the outline rect. After loading changed card code, toggle mentat-gpu-cards-mode before
measuring.
