# A container cell keeps its rare fields behind a side box

Every promoted element, `for` variable and rw argument is a `ContainerCell`,
and each one carried an `of`-constraint lock, a QuantHash weight lock, an
`is default` lock, snapshot counters, a name, a readonly code and three flags
inline: ~128 bytes. ADR-19505's option C (#21146) slims it.

The constraint, QuantHash weight, default and snapshot counters now live in
one side box, allocated the first time any of them is given a value. A census
over the bench rows decided what stays inline: every cell bench-array and
bench-hash make (30,000 each) is *named*, so the name, the readonly code and
the native / untyped / side-edge flags share the box's word while there is no
box (`src/value/cell_meta.rs`). Naming a cell never allocates; the inline
bits move into the box when one is made, by a single compare-exchange that
racing updaters retry against.

`size_of::<ContainerCell>()` drops to 40 bytes, pinned by a test. The next
slice folds the `bound` word into `published` (the ADR-8069 amendment) for the
issue's 32-byte target.

Paired callgrind A/B (release, both binaries at the same path):

| row | before Ir | after Ir | allocations |
| --- | ---: | ---: | --- |
| bench-hash | 112,170,659 | 110,844,303 (-1.2%) | 67,340 = |
| bench-hash+jit | 42,223,285 | 40,886,878 (-3.2%) | 28,663 = |
| bench-array+jit | 29,282,447 | 29,018,512 (-0.9%) | 9,852 = |
| bench-json-fast-encode | 190,815,707 | 190,864,954 (+0.03%) | 109,234 → 109,414 |
| bench-ripemd-rounds | 224,770,588 | 224,888,706 (+0.05%) | 105,770 → 105,779 |

bench-json-fast-encode's extra allocations are the boxes of its few
constrained cells, about three per encode.
