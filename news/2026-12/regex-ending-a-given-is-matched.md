# A regex that ends a sunk `given` is matched

- `/(\w)=(\w)/ given $line; say $0` matches. A regex literal at the end of a `given`, `when`,
  `default` or `with`, block or modifier, was left unmatched when nobody read the value of the
  statement; `$/` kept what it held before.
- `sub ::x { }`, `method ::x { }`, `multi ::x`, `proto sub ::x` and `token ::x { }` declare `x`.
- `class C does R[|(1, 2)] { }` spreads the list, capture or hash over the parameters of the role,
  as `$obj does R[|(1, 2)]` did.
