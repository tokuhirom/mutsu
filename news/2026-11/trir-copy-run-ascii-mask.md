# A TRIR copy run answers an ASCII codepoint with one bit test

A fused copy loop (`ShiftCopyRun`, `news/2026-11/trir-copy-and-scan-loops-are-one-op.md`) used
to walk the loop's compare-and-branch tests for every codepoint it copied. For
`unjsonify-string` that is three tests per character (`\`, tab, newline), about 90
instructions each time through the batch.

The answer depends only on the codepoint. The loop compile (`peephole_copy_loop.rs`) now walks
the tests once for each codepoint below 128 and keeps the results as a 128-bit mask in
`TrChunk::copy_masks`, which the op indexes by its new `plan` field. An ASCII codepoint the mask
copies takes one bit test. Any other codepoint (an escape, a tab, or anything non-ASCII) still
walks the tests.

`bench-json-fast-decode` (+jit, callgrind, one workload): 1,079,379,641 → 1,054,128,410
instructions (-2.3%). `CACHE_FORMAT_VERSION` is 78 for this field and the TRIR ops added
earlier in the campaign.
