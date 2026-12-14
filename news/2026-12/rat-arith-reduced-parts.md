# Rat `+ - * /` compute the reduced result without a gcd of the products

A plain `Rat`/`Int` pair took the opcode fast path of #19312, but every
result was built as the full cross products (`an·bd + bn·ad` over `ad·bd`)
and then reduced by a gcd of those products. Its operands are already in
lowest terms with a positive denominator (every `Rat` is built that way), so
the textbook formulas (Knuth, TAOCP 4.5.1) give the reduced result directly
and keep intermediate values small: an `Int` operand of `+`/`-` needs no gcd
at all, `+`/`-` of two Rats takes the gcd of the denominators, and `*`/`/`
cross-cancel before multiplying. A result that overflows i64 still takes the
general path and its `BigRat`/`Num` answer.

Reading the operands no longer builds a `ValueView` either: the Rat and Int
parts and the big-integer check are tag probes.

Measured on a release build (callgrind instructions): on
`benchmarks/poly-call.raku`, `exec_add_op` went from 7.66M (6.1% of the run)
to 5.42M (4.4%), and the whole run from 125.9M to 122.5M. The loop
`for ^N -> $i { $t = $t + 1/3 }` is 1,278 instructions per iteration.
