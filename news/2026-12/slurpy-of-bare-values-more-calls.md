# More calls fill a slurpy with bare values

A `*@x` filled from plain values only is immutable, as in rakudo; mutsu now sees this for more calls (#23158):

- `sub f { @_[0] = 3 }; f(1)`, `{ @_[0] = 3 }(1)`, `sub f(*%h) { %h<a> = 2 }; f(a => 1)` and a block's `%_` are refused with `Cannot assign to an immutable value`. A named argument taken from a variable stays writable.
- The call may pass a slip of a list literal (`f(|(1, 2))`), a ternary, `&&`, `||` or `//` of plain values, a type object, or the result of a method such as `.chars`.

A block nested in another block that reads `@_` or `%_` has its own: `{ my &b = { @_[0] = 3 }; b($v) }` wrote the outer block's and died. An outer block still shares the `@_` it has read before the inner block, or that its signature declares.
