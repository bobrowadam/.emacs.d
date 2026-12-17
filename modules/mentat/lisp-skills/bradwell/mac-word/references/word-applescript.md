# Word AppleScript pitfalls

- Rendered formatting: read e.g. color of font object of text object of
  paragraph i of d; it reflects style inheritance, and auto reads as 000.
- Revisions belong to a text range, and COUNT fails on them; iterate
  (get revisions of text object of d).
- Call OFFSET outside the Word tell block, or Word rejects it.
- Word reports /tmp paths without the /private prefix.
- Wrap saves in with timeout of 20 seconds, as EXPORT-PDF does, so a
  dialog fails the call instead of blocking it.
