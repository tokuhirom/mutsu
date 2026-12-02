# `$list[a..b]` of plain values skips the general subscript path

A positional slice runs a long series of index-shape probes before it reaches
the `(Array, Range)` arm. The probes cover containers, proxies, Failures,
mixins, allomorphs, lazy Seqs and itemized indices. For a three-element slice
that cost about 4k instructions. `bench-ripemd-rounds` does `$A[1..3]` on
every reduce step.

A slice of a plain `List`, or an itemized one, by an in-range `Int` Range now
answers the selected elements directly, the way the element fast path
already answers `@a[$i]`. It also requires every selected element to be a
plain value. Every other shape keeps the general path: an `Array`'s
containers, a container element, a miss, and a user `postcircumfix:<[ ]>`.

`bench-ripemd-rounds` does 4.1% fewer instructions. #19686.
