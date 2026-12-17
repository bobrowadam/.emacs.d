# Verify Pi prompt overrides offline

1. Check docs/extensions.md and dist/core/system-prompt.js. Empty strings in
systemPromptOptions.sections are skipped; blank a section with one space. A nonempty
customPrompt omits native tools, rules and docs together. Preserve combined toolGuidelines
and promptGuidelines except targeted bullets.
2. Use a disposable agent dir, in-memory SessionManager and SettingsManager, ModelRuntime
with refreshOnCreate false, and a mock claude-bridge provider on loopback. Mirror
mentat--session-extension-files order: native overrides before Behaviors,
prompt-observability last. Replace session.agent.streamFunction.
3. Import toBridgeContext via Jiti (see cache-warning-offline) and pass full context
including system messages. Compare with the latest prompt-observability
effectiveSystemPrompt. Check Lisp bullets and provider tool declarations separately.
4. Check the inspector with (mentat--prompt-inspector-prompt-sections data nil) without
displaying a buffer.
5. Measure with Behaviors on and off, fresh and switched mid-session, comparing order too.
Report offline parity separately from live and billed usage.
