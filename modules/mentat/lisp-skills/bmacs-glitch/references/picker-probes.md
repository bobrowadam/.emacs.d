# Probe picker candidates, order and actions

- Empty picker: identify the live command first via (active-minibuffer-window): prompt,
contents, vertico--total. Session open, Inbox recipient and composer reference pickers have
separate policies. Count eligible and predicate-passing entries from the origin buffer
without previewing; that's a data-path check, not proof of display. If closed, ask for prompt
and query.
- Filter label: trace eligibility separately from label matching and check caller bindings.
Inbox ignores grouping, so a grouping-only filter can name an empty rule set.
- Initial order: seed conflicting priorities, enable Vertico, wrap the real command in (catch
'sample ...) and append to minibuffer-setup-hook a lambda calling (vertico--exhibit) then
throwing prompt and vertico--candidates.
- Missing candidates: match live styles, frontend and scope. From minibuffer-setup-hook
schedule a timer that records state and feeds unread-command-events; sample in a local
post-command-hook and exit with abort-recursive-edit. Blank input can still have an active
scope.
- Picker sends: stub mentat--rpc-call, drive both minibuffers in one macro and inspect queued
submissions vs entries before acknowledging. Set mentat--session-active-prompt for busy turns.
- Embark: mirror live prompter, styles and integrations; trace embark--act. Embark can quit
the minibuffer before dispatching, so a quit isn't failure. Check draft unchanged and no
submission.
