# An `is rw` parameter of a native variable stays a reference to it

- `sub through($y is rw, :$k) { raw($y) }`, called with a `my int` variable, died with `Cannot assign to an immutable value` when `raw` stored to its `is raw` parameter. Only signatures of plain positional parameters worked. The parameter now hands on its reference to the variable for every signature.
- A multi call with such a parameter (`multi m(int)` beside `multi m(Int)`) takes the `int` candidate, as in Rakudo.
