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
