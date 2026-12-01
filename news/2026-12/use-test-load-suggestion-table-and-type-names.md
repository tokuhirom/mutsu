# `use Test` stops parsing two whole tables on every load

Loading `Test` cost ~38M instructions per process against ~2.6M for an empty
program (#19821). Two of the heaviest items were one-time tables that every
`use Test` program built on its first use:

- **The "did you mean" candidate table.** `Test`'s `END` block calls
  `.?close` on its output handles. When no test ran they are `Any`, so each
  call misses and builds an `X::Method::NotFound`. The first miss built the
  suggestion candidates from a table of every owner's methods, parsed out of
  the whole Rakudo method snapshot (~4.2M instructions). It now reads only
  the owners in the receiver's MRO, through the snapshot's existing
  per-owner index, and drops duplicates with a set instead of a linear scan.
- **The CORE setting type names.** `core_type_names::contains` hashed all
  1,585 names into a SipHash set on its first call (~1.3M). The compiler now
  computes the byte spans of the sorted list, and a lookup is a binary search
  over them.

On a non-incremental release build, `mutsu -e 'use Test'` drops from 40.3M
to 34.9M instructions (-13.3%).
