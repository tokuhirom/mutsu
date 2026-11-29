# TRIR runs an index-driven codepoint scan as one op

JSON::Fast's `str-escape` walks the `NFD` of each key and string value by
index: `++$i < elems($codes)`, `$code = atpos_i($codes, $i)`, then a chain of
tests on `$code` that leads every character needing no escape straight back to
the loop head. In TRIR that was six ops plus the tests per character, most of
what a `to-json` of short strings spent inside `str-escape`.

The tests read nothing but `$code`, so where a codepoint goes is decided by its
value alone. TRIR's fusion pass now recognizes the loop head and replaces it by
one `IndexScanRun` op, which goes round in place while the codepoint would walk
the tests back (an ASCII mask precomputed when the routine is compiled) and
leaves for the tests or the loop exit exactly where the six ops would. The ops
stay behind it, so an escape runs them one by one and comes back to the fused
head.

Pinned by `t/vm/codegen/adr0112-trir-index-scan-op.t` (every path through the
tests, TRIR on == off == rakudo's transcript).
