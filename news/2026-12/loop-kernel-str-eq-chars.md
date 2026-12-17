# Loop kernels compare `Str` values and count their characters

Loop kernels now handle `eq` and `ne` between `Str` value lanes and `Str`
constants. That covers `$a eq "x"`, `$a ne $b` and comparisons of `~`
results. A loop kernel can also read `.chars` of a lane as an `Int` (ADR-22513
stage V3). This builds on the `Str` value lanes from stages V1 and V2. Each
comparison or count is one leaf helper call through `str_prim`, the same
implementation the generic operators use. At entry, the kernel checks the
following:

- no user `infix:<eq>` or `infix:<ne>` is in scope;
- no user `^find_method` is in scope;
- every `.chars` site reaches the built-in method.

A loop that would get a different answer stays on the generic path.

The new differential test `t/control/loop-kernel-str-value-differential.t`
runs eleven loop shapes three ways: kernels on, kernels off and the JIT off.
The shapes cover `~`, `eq`/`ne`, grapheme counts, NFC-equal text, bails in
the middle of an iteration and an inlined `Str` method. The three
transcripts must match each other and rakudo's answers.
