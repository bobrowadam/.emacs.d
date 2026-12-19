# Evaluate latency and retrieval behavior

Production replay: approved, read-only, serial, strict timeouts. Match scope, tools and permissions. Compare answered slow cases by workload. Time operations; isolate stages on timeout. Check cancellation, overlap baseline, fallback budget and quality.

Blind recall A/B: freeze eligible IDs before launch. Exclude parent and whole transcripts with eval markers, including tool results. Gate search and read alike to prevent sibling leaks. Verify gold exchanges remain readable. One fresh child per question and variant; vary only treatment.

Pair Pi calls and results by ID. Count executed invocations within batches, not validation failures. Reformulation needs a changed query after results; score scoping separately. Time user to final record. Summed totalTokens includes cached prefixes; measure context growth by prompt delta (input + disjoint cache reads/writes).

Run Ledger in foreground Lisp for Pi context. Blind reader to all but evidence. Require user turns; score inclusion, first citation and corrected facts separately (chronological order). Split scorer and reader costs. Repeat fixed cases before attributing variance.
