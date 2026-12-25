# `once` in a nested block runs again when the block is entered again

A `once` inside a loop, an `if`, a bare block or a `try` ran a single time in
the whole program, or once per call of the outer routine. It belongs to the
block that holds it now, as `state` does: `for ^2 { for ^3 { once $r++ } }`
adds two.
