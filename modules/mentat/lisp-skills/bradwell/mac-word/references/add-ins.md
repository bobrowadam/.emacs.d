# Inspect or compare Word add-ins on Mac

1. Copy one synthetic DOCX per add-in before opening it. Italicize the
   target, bold a neighbor and keep an unchanged sentence in the same
   paragraph to expose formatting loss and overbroad edits.
2. Check `defaults read com.microsoft.Word OfficeWebAddinDeveloperExtras`.
   `1` means enabled. For setup see [Microsoft's Mac debugging guide](https://learn.microsoft.com/en-us/office/dev/add-ins/testing/debug-office-add-ins-on-ipad-and-mac).
3. Have Bob right-click inside the task pane → Inspect Element → Console.
   Check the pane's JavaScript context:

   ```js
   [typeof globalThis.Word?.run, typeof globalThis.Word?.RequestContext]
   ```

   Two `function` results confirm API access, not which calls the pane uses.
   To trace, START-TRACE with a label per add-in; Bob pastes the copied
   script into that pane's Console before submitting the prompt. Read with
   TRACE-CALLS. A `send failed` warning means the pane's CSP blocks the
   collector; have Bob run `copy(wordTrace.lines.join('\n'))` instead.
   A trace misses calls through other frames or previously bound methods.
4. Use the same selection, tracking setting and prompt on each fresh copy.
   Verify revision boundaries and rendered formatting independently of the
   trace; identical final text can hide a whole-paragraph replacement.
