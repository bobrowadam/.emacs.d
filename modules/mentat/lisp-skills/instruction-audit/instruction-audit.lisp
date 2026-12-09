(defpackage "INSTRUCTION-AUDIT"
  (:use "CL")
  (:documentation "Audit the instructions agents load for stale or conflicting rules.

Use this when Bob asks to check skills, role and guide files, AGENTS.md
files or memory for rules that could push agents the wrong way: helpers,
files or workflows that no longer exist, two rules that conflict, and
corrections appended next to the text they were meant to replace.

1. Collect the corpus.  Write each group's text to one file under
   /tmp/instr-audit/, headed \"===== SKILL NAME (DIR) =====\" per skill, so
   later greps can name the source: bundled skills, dev-skills, each entry of
   *SKILL-ROOTS*, Pi skills in ~/.pi/agent/skills/ and
   ~/.agents/skills/, role and guide files (~/dotfiles/bradwell/*.md,
   ~/.emacs.d/modules/mentat/*.md), every AGENTS.md agents load, and
   ~/.mentat/memories/MEMORY.md and USER.md.  Take skill text from (doc
   'NAME) so the corpus matches what agents read, plus references/*.md.

2. Check references mechanically, then confirm each hit by reading its
   context before reporting it:
   - PKG:SYMBOL: FIND-SYMBOL and FBOUNDP, and for keyword arguments compare
     SB-INTROSPECT:FUNCTION-LAMBDA-LIST.  A keyword that is a positional
     value, such as (worktree:finish dir :remote :delete), is not a
     keyword argument; most keyword hits are these false positives.
   - Emacs functions: (emacs-eval \"(fboundp 'NAME)\").  Never call them.
   - Paths: check each against the repositories the file applies to.  A
     monorepo-relative path may sit under a service directory, so search
     with git ls-files \"*NAME*\", not a recursive DIRECTORY of the
     monorepo, which times out.
   - Tool names: Pi skills shared with Hermes may name Hermes-only tools
     such as script_save; flag them only where Mentat agents would follow
     them.

3. Read the corpus whole for meaning.  Grep commit, merge, approval,
   subagent and sub-session rules across all files and compare them side
   by side; they conflict most often.  Grep phrases such as \"There is
   no\", \"no longer\" and \"Do not use X\" for corrections kept beside
   stale callers elsewhere: the fix is to correct the callers, then turn
   the correction into the plain rule.  Note duplicated paragraphs and
   memory entries that repeat an always-loaded AGENTS.md.

4. Report before editing.  Lead with the stale references that will make
   an agent fail, most urgent first, then appended corrections, duplication
   and what you checked and found consistent.  Link each file, and give
   each fix as replacement text in a fenced block.  Ask Bob before applying
   any change; change skills in his roots as lessons and other instruction
   files as ordinary edits, as (doc 'skill-authoring) describes."))
