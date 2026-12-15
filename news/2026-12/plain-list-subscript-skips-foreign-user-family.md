# `@a[$i]` skips user subscript candidates that cannot take a list

A module that exports its own `postcircumfix:<[ ]>` for its own type
(`Math::SparseMatrix`'s `multi sub postcircumfix:<[ ]>(Math::SparseMatrix:D
$mat, $index)`, `Pretty::Table`'s) made every element read of an ordinary
Array or List in the program go through the full multi resolution of that
family before CORE answered: about 8,000-11,000 instructions for a read the
fast path answers in about 50. The same happened inside a block that imported
such a family lexically.

Before resolving, the subscript now asks whether any candidate of the family
could take a plain built-in list by the nominal type of its first positional
parameter. A `where` clause or a sub-signature can only narrow a candidate, so
when every candidate's first parameter names a type a plain `List`/`Array` is
not (`Mat:D`), the family is skipped and CORE answers. The answer is memoized
per function-table version (or per lexically imported family) and list kind.
An untyped, slurpy, capture, coercion, parameterized or subset-typed first
parameter, a typed or native array, a `proto` that shadows CORE and a family
handed out by `sub EXPORT` keep the full resolution.

Measured with callgrind on Raku-Application-Benchmarks (#21074), same main
commit for both sides: Classification 110.3G -> 69.5G instructions (-37%),
Quantile-regression-fittings 92.4G -> 68.4G (-26%). A reduced repro
(`@a[$_ % 10]` in a loop with such a family imported) went from 10,885 to
3,334 instructions per iteration, and from 11,182 to 2,010 inside the module
that declares the family.
