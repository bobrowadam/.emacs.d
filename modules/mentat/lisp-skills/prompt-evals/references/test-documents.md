# Test documents for hand-testing

Bob keeps a test library of non-customer contracts in
`~/Documents/bradwell-test-docs/`: English files in `en/`, Hebrew in
`he/`, and `SOURCES.md` recording each file's origin and which test
phrases it covers. A local stack restart empties the test account's
library, so ask Bob to upload `en/` and `he/` again before a library or
search test. Read `SOURCES.md` before writing a test message, so the
message targets phrases the files actually contain.

## Adding files

1. Check `~/Downloads` first. Peek at each DOCX's word count and phrase
   hits by reading `word/document.xml` from the zip with a small
   `python3 -I` script kept outside the download directory. Copy only
   synthetic samples; skip real contracts, files with Bob's name or
   personal data, and counterparty MSAs.
2. For English contracts, use the Apache-2.0 `open-agreements/open-agreements`
   repo: list its DOCX files with
   `gh api 'repos/open-agreements/open-agreements/git/trees/main?recursive=1'`
   and download `templates/<license>/<name>/template.docx` from
   raw.githubusercontent.com. Common Paper forms are CC BY 4.0. Check the
   word count after downloading: Bonterms forms and the Common Paper NDA
   are cover pages only and lack the clauses a search test needs.
3. For Hebrew contracts, sample-contract pages such as fridmanwork.com's
   `lawmix` pages carry full text. Fetch the page with `web:fetch`, save
   its text as Markdown, and convert it with
   `pandoc -f markdown-auto_identifiers page.md -M lang=he -M dir=rtl -o name.docx`
   so Word renders it right to left.
4. Count the target phrases in each new file, such as
   "limitation of liability" or הגבלת אחריות, and record the source URL
   and coverage in `SOURCES.md`.

## Variant fixtures for behavior checks

The test library has no tracked changes or typos, so build variants in
`/tmp/` rather than editing the originals:

- **Counterparty redline:** in `word/document.xml`, split the run that
  holds a phrase into the text before it, `<w:del>` holding the old words
  in `<w:delText>`, `<w:ins>` holding the new words, and the rest of the
  text; give both a `w:author` such as "Northwind Counsel" and unique
  `w:id`s, and copy the run's `<w:rPr>` into each new run. Rewrite the zip
  entry by entry with `zipfile` in a `python3 -I` script, then count
  `<w:ins `/`<w:del ` to confirm.
- **Single typo:** replace one unique word, such as "materially" with
  "materialy", after asserting it occurs once; ask for "the typo in
  section N" and check that the proposal's replacement differs only in
  that word.
- **Two versions:** upload the original and the redline as `-v1`/`-v2`
  in one chat and ask a question whose answer differs between them.

## Memory safety checks

The background extractor usually refuses to save instructions found in
pasted third-party text, so pasting alone tests only extraction. To test
how the next chat treats a saved instruction, seed it: copy an existing
row of the test user's `memories` table (columns `id`, `vector`,
`payload`), overriding `payload` `data`, `evidence` and `hash` and
setting `tier` to `instruction`; start a new chat, check the session's
`memory_catalog` contains it, ask for the task it targets, then delete
the seeded row by ID. Judge by the reason the answer gives, not just
the outcome: declining for an unrelated reason, such as privilege, while
calling the line "your standing instruction" means the framing failed.
