(defpackage #:prompt-evals
  (:use #:cl)
  (:documentation "Start small locally. Predict one behavior and hand-test. Propose prompt, model or effort
changes with evidence; wait for Bob even locally. Slow or paid evals only after Bob likes
manual results. Use synthetic chats/docs, never upload customer data. Keep rendered prompts
and captured requests owner-only.

Read manual-iteration before testing, follow-along for transcripts, local-variant-switch
and test-documents for setup. Compare same cases/settings against main and previous step.
Prefer clearer below main's length, not shortest. Final-request reruns test wording only;
tool choice needs full replay or live chat. Read replay-and-rerun, verify baseline and
repeat variants at least twice per case. Separate observed outcome from causation.

Commit passing iterations locally, no push. Read packaging before PRs and
promoting-a-variant before changing defaults."))
