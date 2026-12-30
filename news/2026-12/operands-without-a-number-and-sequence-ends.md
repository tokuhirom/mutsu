# Operands without a number, and sequences that end at a `Duration` or a set

- `0.5 ... Duration.new(3)` and `-1 ... set(1)` end; they ran on for ever.
- `Failure` (the type object) is refused as an operand of the numeric and the
  set operators, where it counted as 0. `Mu` is refused beside `(-)`, `(elem)`,
  `~|`, `~&`, `~^` and `=~=`.
- `=~=` refuses a type object, a set, a buffer and a `Date`.
- `<1i> div 1` and `<1i> +& 1` say that the imaginary part is not zero; they
  answered 0.
- `Duration.new(3) + NaN` and `now - Inf` are refused.
- A `method x` beside `my $.x` or `our $.x` in one class is refused as a second
  method of the name.
