# Trace file writes, processing and viewing

1. Trace `PutObject` through `S3ClientWrapper.saveFile*`, scoped streams and
   direct writers like Fischer. Keep allowlist and signature checks beside
   the common writer. Preserve streaming, aborts and conditional writes.
   Opaque keys lack extensions. Count extension/MIME pairs in aggregate;
   check scoped rules for legitimate generic MIME values.
2. Measure PDF active content and unreadable files separately before
   choosing rejection or sanitization. PDF JavaScript can pass GuardDuty.
   Compare local parsing with `pypdf` in knowledge-py: copying, queues and
   outages affect uploads. Check stored streams before release.
3. A clean verdict doesn't isolate parsers. Check pod access and limits
   for LibreOffice in files, Poppler and Pillow in knowledge-py, and archive
   expansion. Identify parsing before validation.
4. Verify auth, disposition, nosniff and CSP. Trace `createObjectURL` to
   its consumer: blob pages inherit app origin, not API headers. Distinguish
   downloads and media from navigation. Check HTML sandbox and PDF options.
5. Compare upload caps and app/WAF rate limits with Vault folder bursts.
