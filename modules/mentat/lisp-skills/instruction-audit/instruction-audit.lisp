(defpackage "INSTRUCTION-AUDIT"
  (:use "CL")
  (:export "CHECK")
  (:documentation "Audit the instructions agents load for stale or conflicting rules.

Use this when Bob asks to check skills, role and guide files, AGENTS.md
files or memory for rules that could push agents the wrong way: helpers,
files or workflows that no longer exist, two rules that conflict, and
corrections appended next to the text they were meant to replace.

For a specific Mentat reply that appears to follow stale guidance, start
with the affected turn rather than a corpus sweep. Use
SESSIONS:SEARCH-TRANSCRIPT (doc 'sessions) with a distinctive reply phrase
to find the saved JSONL file and message line. Read the matching run's
prompt-observability-prompt record and its data.effectiveSystemPrompt;
the current role file does not prove what Pi assembled for that turn.
Follow parentId from the reply, using the compaction's firstKeptEntryId
and summary to distinguish retained context from older archived messages.
Check the actual tool calls and results before treating a skill as read:
a prompt directing the model to consult a skill is not the skill text.
Identify whether any matching text was an instruction, an earlier model
reply, or a quoted search hit. An earlier malformed reply can serve as an
example without being a rule. Report the Pi prompt as such: a provider
bridge can reconstruct it, so it is not proof of the final model request.
If a format is only named, recommend putting its shortest valid grammar
where the model is instructed to use it, rather than broadening the parser.

For Mentat reply style, group turns by actual provider and model, not
profile defaults: quota fallback and manual switches can change both.
Check the installed adapter's verbosity setting and any preset it adds.
Measure visible final replies separately from tool-step text, thinking,
reference and outcome blocks, and question cards. Compare like tasks and
check for lost facts before recommending shorter replies.

Keep Bob's model-specific preferences in the profile's :model-guidance,
not global AGENTS.md. Match provider/model before provider alone. Verify
in an isolated Pi session with a stub stream: switch to an unmatched
model and back, checking getCurrentSystemPrompt on each request for one,
zero, then one copy. Use Mentat's mentat-prompt-sections.test.ts as a
fixture. Check the effective prompt, not raw historical section patches.

For a broad audit:

1. Collect the corpus.  Write each group's text to one file under
   /tmp/instr-audit/, headed \"===== SKILL NAME (DIR) =====\" per skill, so
   later greps can name the source: bundled skills, dev-skills, each entry of
   *SKILL-ROOTS*, Pi skills in ~/.pi/agent/skills/ and
   ~/.agents/skills/, role and guide files (~/dotfiles/bradwell/*.md,
   ~/.emacs.d/modules/mentat/*.md), every AGENTS.md agents load, and
   ~/.mentat/memories/MEMORY.md and USER.md.  Take skill text from (doc
   'NAME) so the corpus matches what agents read, plus references/*.md.
   Add the text Mentat injects from code, which no file above holds:
   (memory:prompt-section), SKILLS_HEADER in Mentat's
   pi-extensions/src/mentat-lisp-kernel.ts and the review prompts in
   mentat-learning-prompts.ts. Check the profile's :agent-features and
   :extensions in bob-mentat.el and the run's recorded prompt before
   attributing a rule to it. Distinguish background review instructions
   from user-facing ones; source presence does not imply activation.

2. Check references mechanically, then confirm each hit by reading its
   context before reporting it:
   - Run (instruction-audit:check).  It lists PKG:SYMBOL names that are
     not exported, (doc 'NAME) calls naming no skill, backquoted Emacs
     names that Emacs does not define, and the lint findings, such as
     overlong-line, of the skills in Bob's roots.
   - Keyword arguments: compare SB-INTROSPECT:FUNCTION-LAMBDA-LIST.  A
     keyword that is a positional value, such as (worktree:finish dir
     :remote :delete), is not a keyword argument; most keyword hits are
     these false positives.
   - Paths: check each against the repositories the file applies to.  A
     monorepo-relative path may sit under a service directory, so search
     with git ls-files \"*NAME*\", not a recursive DIRECTORY of the
     monorepo, which times out.
   - Tool names: Pi skills shared with Hermes may name Hermes-only tools
     such as script_save; flag them only where Mentat agents would follow
     them. Distinguish a native Pi tool from an executable: a bash code
     fence or a script run with bash does not require Pi's bash tool.
     Check symlinked project skills and prompts at their targets, since
     ordinary recursive searches can skip them.
   - Before removing a tool, check actual use across current and former
     checkout paths. Filter JSONL entries by timestamp, deduplicate
     assistant toolCall blocks by ID across copied history, and match
     toolResult messages by toolCallId. Use durationMs and isError, not
     gaps between turns. Report unmatched calls separately and redact
     command examples before printing them.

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

(in-package "INSTRUCTION-AUDIT")

(defun emacs-names (files)
  "Return the backquoted Mentat and Bob Emacs names in FILES, each with the
first FILE:LINE naming it."
  (let ((names (make-hash-table :test #'equal)))
    (dolist (file files)
      (loop for line in (uiop:read-file-lines file)
            for number from 1
            do (cl-ppcre:do-register-groups (name) ("`\\(?((?:mentat|bob)[-/][\\w/-]*\\w)(?=[`'\\s)])" line)
                 (unless (gethash name names)
                   (setf (gethash name names) (format nil "~A:~D" (uiop:native-namestring file) number))))))
    names))

(defun undefined-in-emacs (names)
  "Return those of NAMES that Emacs defines as no function, variable or face."
  (when names
    (let ((*read-eval* nil))
      (read-from-string
       (mentat-kernel:emacs-eval
        (format nil "(mapcar #'symbol-name (seq-remove (lambda (s) (or (fboundp s) (boundp s) (facep s))) '(~{~A~^ ~})))"
                names))))))

(defun check ()
  "Print step 2's mechanical hits across SKILL-AUTHORING:INSTRUCTION-FILES as
FILE:LINE: MESSAGE, then the lint findings of each skill in Bob's roots."
  (let* ((files (skill-authoring:instruction-files))
         (names (emacs-names files)))
    (loop for (file line message) in (skill-authoring:stale-references-in files)
          do (format t "~A:~D: ~A~%" file line message))
    (dolist (name (undefined-in-emacs (sort (loop for name being the hash-keys of names collect name)
                                            #'string<)))
      (format t "~A: Emacs defines no ~A.~%" (gethash name names) name))
    (loop for name being the hash-keys of mentat-kernel::*skill-files* using (hash-value asd)
          when (some (lambda (root) (uiop:subpathp (truename asd) root)) (skill-authoring:writable-roots))
            do (dolist (line (uiop:split-string (with-output-to-string (*standard-output*)
                                                  (skill-authoring:lint name))
                                                :separator '(#\Newline)))
                 (when (and (search " [" line) (not (search "[unknown-" line)))
                   (format t "~A~%" line)))))
  (values))
