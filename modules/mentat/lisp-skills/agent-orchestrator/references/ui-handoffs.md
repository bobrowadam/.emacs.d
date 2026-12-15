For a new built-in Mentat quick prompt, specify its transcript card and
label in the handoff and reuse the shared quick-prompt animation. For prompt
presentation changes, require evidence from real sends in isolated Emacs
and replay those same records. Cover distinct send paths and the smallest
valid input (for a collection, a final request with no prior items), because
a hand-built fixture can supply a header or metadata the real send omits.
Check the rendered card and its expanded view, not just RPC success.
When changing a workflow that used to expose a diff, preserve the actual
change in the disclosure even if approval goes away: render worker notes
as Markdown and show the committed Git diff separately, since the receipt
and prose cannot substitute for the patch.
For isolated Emacs checks that write fixtures, set the temporary home,
registry and Pi paths before loading Mentat and assert the resolved paths
before the first write: a registry default computed at load time can still
point at Bob's real registry after the Emacs directory changes.

For a missing session in a picker, trace the target ID from the registry
through the caller's eligibility checks, then the picker's filters and
preferred row. Check the label separately: evaluate (mentat--open-filter-name
nil nil nil :any) in live Emacs to see which saved name matches empty rules.
The picker ignores grouping, so a name alone does not prove a filter was
loaded. For Inbox → Send to session, test with only closed recipients and
verify that browsing or canceling starts nothing, while confirmation resumes
only the selected session and delivers the edited prompt once.

For peer traffic, specify one expandable line per communication, not a raw
handoff preview plus a redundant send-tool row. Keep mixed tool work and
errors visible. Require click and RET on each session name to open its
registered ID in folded and expanded views. Replay a real grouped creation
in live Emacs and from history. Verify one named link per child with its
handoff under disclosure, not another unnamed send row. Include a separate
send to the same child: recipient identity alone cannot identify a handoff.
When routing and rendering change
together, give the UI owner the runtime's emitted event shapes, including
sender-side status events. Replay both ends: an incoming reply can render
correctly while its sender sees a raw receipt or no failure indication.
For a compact external notification, specify a source and short preview with the
full message available on expansion. Keep the model-facing untrusted-data
envelope unchanged; it belongs to delivery, not presentation. Use a
sanitized captured notification for live and replay checks so a fixture
does not miss the wrapper that the transcript actually receives.

For transcript visibility and view controls, audit the existing modes,
settings and keys first. Compare the options with the same representative
mixed turn in isolated Emacs. Judge the default by what Bob can act on
while the agent is running, what stays inspectable without adding clutter,
and how easily he can switch views repeatedly without reopening a menu.
Keep the handoff exploratory and wait for Bob's choice before implementation.
If a view would render full tool results, measure the switch through redisplay
on typical and large retained results, against the bounded baseline. If slow,
profile buffer construction separately from redisplay before proposing GPU work.
Keep a ready view shortcut separable from a slower preview change.
For streaming UI, specify whether updates arrive during argument generation
or execution. For Lisp edits, request one standalone native-style diff per
file change as it lands, not a guess from generated code: paths and edits
can be computed. Verify with two edits separated by a pause in one call;
the first diff must appear before the second edit. Keep unrelated output
and errors visible without a redundant edit-only row.
Inspect the affected tool's own preview while that tool
is still running, then again after it completes. A completed preview shown
while another tool runs does not demonstrate that the preview streams.
Report mockups, shipped controls, and live behavior separately.
Reject UI evidence captured with no real input, such as a footer saying it
needs a conversation buffer or a list showing no matching sessions: an
empty fixture shows the widget exists, not that it renders real data.
Before merging, check the feature in Bob's live Emacs or report the gap.
