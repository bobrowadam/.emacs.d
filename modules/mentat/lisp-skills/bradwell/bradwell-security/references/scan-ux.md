# Estimate user impact before gating file access

1. Verify GuardDuty per bucket. Trace `ScopedStorageService.scanStatus`
   through `useRealEstateRequestDetail` for a working example. A shared
   writer doesn't gate reads: enforce access server-side and show pending,
   rejected and failed states in consumers. Define refresh and timeout UX.
2. Observe new checks without weakening existing gates. Chat already waits
   for extraction in `FileAttachmentAdapter`. If scanning runs in parallel
   and Send needs both, measure max(0, scan ready − otherwise ready) per
   send across all attachments. Report fraction delayed and median/p95
   added wait, not just scan time. Count preview, download and share attempts
   before verdict. Report failed and unsupported scans separately.
3. Avoid blocking a Vault batch on one file. Measure repeated scan cost
   and latency for edits and generated files. Tie verdicts to versions:
   an old clean result must not release an overwrite. If extraction runs
   first, account for in-flight indexing and remove flagged content and
   embeddings (`KnowledgeClientService.deleteFileContent`).
