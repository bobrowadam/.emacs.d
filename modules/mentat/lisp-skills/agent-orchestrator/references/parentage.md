# Take over an orchestrator or restore missing parent links

Request a final handoff with :reply t covering work, decisions, changes, reminders and next steps. Compare with list-children. Move approved direct children with set-parent; their subtrees follow. Transfer reminder obligations before killing. Verify both parents' child lists. Wait for the handoff and resolve remaining children before closure: killing cascades to non-durable descendants. Verify killed_session_ids contains only the intended session.

To group a feature under a new orchestrator: match sessions by the feature's issue hierarchy, not names. Create the parent with sessions:create :parent (mentat-kernel:session-id) :role and claims as "issue:BRA-N". Then set-parent each direct child. Its handoff names the children, the decisions waiting on Bob and which children still report to the old parent. Forward those reports when they arrive. Ask about sessions outside the hierarchy rather than moving them.

For restoration compare current children with a known-good registry or recorded lists. Creator IDs only identify candidates. Check creation call and receipt in the parent's transcript and search for later moves or detachment. Restore only verified missing edges for registered children when requested. Leave conflicts and ambiguity untouched. Re-list and report restored vs unresolved links.
