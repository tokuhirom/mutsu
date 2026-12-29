# Nothing is created below a missing element of a `List`

- `my @a := (1, 2, 3); @a[4][1] = 5` is refused, as `@a[4] = 5` is. It made the
  List grow. `++«@a` and `--«@a` on a List are refused too.
- `$x ,= 4` on an undefined element or variable starts from `()`.
- `undefine @a[1]` leaves `Empty` where the element held an Array or a Hash.
- `(@a[1, 2] = 8, 9)` of a native array answers a native array.
