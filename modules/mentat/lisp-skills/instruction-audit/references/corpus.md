# Collect active guidance and measure tool usage

Group by source under /tmp/instr-audit/ with skill and path headers. Include DOC output and
references from bundled, dev and private roots, ~/.pi/agent/skills, ~/.agents/skills,
~/dotfiles/bradwell and ~/.emacs.d/modules/mentat roles/guides, loaded AGENTS.md and
~/.mentat/memories/{MEMORY,USER}.md. Include memory:prompt-section, SKILLS_HEADER and
learning prompts. Check profile :agent-features, :extensions and recorded prompt. Separate
background from foreground.

Before removing tools, include former checkout paths, timestamp-filter JSONL, deduplicate
assistant toolCall IDs across copies, match toolCallId results. Use durationMs/isError not
turn gaps. Report unmatched separately; redact commands.
