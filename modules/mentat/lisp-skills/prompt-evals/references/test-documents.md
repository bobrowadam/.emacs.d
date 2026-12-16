# Prepare synthetic document and edit fixtures

Read ~/Documents/bradwell-test-docs/SOURCES.md for phrases. Ask Bob to reupload en/ and he/
after reset. Synthetic only: no real contracts, personal data or counterparty MSAs. Check
Downloads and open-agreements templates (verify licenses); inspect word/document.xml for word
counts and clauses, not just cover sheets. Hebrew samples: pandoc -f
markdown-auto_identifiers with -M lang=he -M dir=rtl. Record URL and phrase hits.

Work on /tmp copies via python3 -I zipfile. Redline: split run, w:del with w:delText, w:ins,
distinct IDs, fictional author, preserve w:rPr. Count insertions/deletions. Upload -v1/-v2
and ask distinguishing question. For typo assert one occurrence, verify only that word
changes. Check memory persistence separately from reading; use synthetic drafts, no sends.
Verify catalog contains rule and marker, compare matching cases, don't attribute unrelated
refusals to guidance.
