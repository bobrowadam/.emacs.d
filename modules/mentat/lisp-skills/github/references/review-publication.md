# Present locally and submit approved reviews

Read review-sessions for coordination. PRESENT-REVIEW uses verified source anchors locally;
:speak t only on request. Publish only authorized decision and comments. Bradwell standing
approval: submit zero-finding approve immediately at reviewed SHA and finish session after
confirmation. Any finding, even Low, waits for Bob.

When Bob approves a report include each finding inline (severity, problem, impact, fix);
minor notes in body. No unauthorized promises. Plain approval uses nil comments.
SUBMIT-INLINE-REVIEW takes full reviewed SHA; (:path P :line N :body B) uses new-file RIGHT
lines, :side LEFT old lines, never diff positions. Confirm each appears on that side. Never
substitute a new SHA. Inspect remote reviews before any retry. Confirm Bob's own post on
correct PR/login/head before cleanup; keep session on mismatch.
