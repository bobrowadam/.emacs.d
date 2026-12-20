# Take over, wrap up or restore parent links

Request a final handoff with :reply t covering work, decisions, changes, reminders and next steps. Compare with list-children. Move approved direct children with set-parent; their subtrees follow. Transfer reminder obligations before killing. Verify both parents' child lists. Wait for the handoff and resolve remaining children before closure: killing cascades to non-durable descendants. Verify killed_session_ids contains only the intended session.

To wrap up your own session: record leftover follow-ups on the issue of the work that will continue them, move each live child to the session owning its follow-up (else the orchestrator), and ask the orchestrator to finish your worktree once you are idle. Cleanup refuses busy sessions, so a session cannot remove itself.

To group a feature: pick sessions by its issue hierarchy, create the parent with :role and "issue:BRA-N" claims, then set-parent each. Hand off pending decisions and which children still report to you; forward those reports. Ask about sessions outside the hierarchy.

For restoration compare current children with a known-good registry or recorded lists. Creator IDs only identify candidates. Check creation call and receipt in the parent's transcript and search for later moves or detachment. Restore only verified missing edges for registered children when requested. Leave conflicts and ambiguity untouched. Re-list and report restored vs unresolved links.
