# Dropping an Int, a Num or Nil is a single test

Every value the interpreter discards goes through the value's drop, which
classified the word before finding that a small `Int`, a `Num` or `Nil` owns
nothing. A call leaves one `Nil` placeholder per argument slot when it moves
its arguments into the frame, and trims them all after binding, so the cost
grew with the argument count. These words are now recognised from their tag
page before any classification.

Across the deterministic benchmark set, `num-arith` runs 4.6% fewer
instructions, `bench-array+jit` 3.9%, `bench-mandelbrot` 3.0% and
`method-call` 2.0%; a few string- and hash-heavy rows run up to 1.3% more,
since a `Str` drop now pays the extra test first (#10184).
